#!/bin/sh

set -e

log() {
    TIMESTAMP=$(date -u "+%Y-%m-%dT%H:%M:%S.000+0000")
    LOGKIND=$1
    MESSAGE=$2
    echo "{\"timestamp\":\"$TIMESTAMP\",\"level\":\"info\",\"type\":\"startup\",\"detail\":{\"kind\":\"$LOGKIND\",\"info\":\"$MESSAGE\"}}"
}

DEFAULT_MIGRATIONS_DIR="/hasura-migrations"
DEFAULT_METADATA_DIR="/hasura-metadata"
TEMP_PROJECT_DIR="/tmp/hasura-project"

# configure the target database for migrations
if [ "${HASURA_GRAPHQL_MIGRATIONS_DATABASE_ENV_VAR}" ]; then
    log "migrations-startup" "database url for migrations is set by $HASURA_GRAPHQL_MIGRATIONS_DATABASE_ENV_VAR"
    HASURA_GRAPHQL_MIGRATIONS_DATABASE_URL=$(printenv "$HASURA_GRAPHQL_MIGRATIONS_DATABASE_ENV_VAR")
elif [ -z ${HASURA_GRAPHQL_MIGRATIONS_DATABASE_URL+x} ]; then
    HASURA_GRAPHQL_MIGRATIONS_DATABASE_URL=$HASURA_GRAPHQL_DATABASE_URL
fi
log "migrations-startup" "database url for migrations is set by HASURA_GRAPHQL_DATABASE_URL"

# Use 9691 port for running temporary instance. 
# In case 9691 is occupied (according to docker networking), then this will fail.
# override with another port in that case
# TODO: Find a proper random port
if [ -z ${HASURA_GRAPHQL_MIGRATIONS_SERVER_PORT+x} ]; then
    log "migrations-startup" "migrations server port env var is not set, defaulting to 9691"
    HASURA_GRAPHQL_MIGRATIONS_SERVER_PORT=9691
fi

# Pass the endpoint of the temporary server explicitly to every hasura-cli call.
# The endpoint in config.yaml alone is not enough: hasura-cli gives the
# HASURA_GRAPHQL_ENDPOINT environment variable precedence over config.yaml, so
# setting that variable on the container would point the CLI elsewhere.
MIGRATIONS_ENDPOINT="http://localhost:$HASURA_GRAPHQL_MIGRATIONS_SERVER_PORT"

# Run hasura-cli against the temporary project in $TEMP_PROJECT_DIR. The
# project layout is fixed by this script, so drop the hasura-cli settings that
# would otherwise override config.yaml and point the CLI at other files. Use
# HASURA_GRAPHQL_MIGRATIONS_DIR and HASURA_GRAPHQL_METADATA_DIR to change where
# migrations and metadata are read from.
hasura_cli() {
    env -u HASURA_GRAPHQL_ENDPOINT \
        -u HASURA_GRAPHQL_MIGRATIONS_DIRECTORY \
        -u HASURA_GRAPHQL_METADATA_DIRECTORY \
        -u HASURA_GRAPHQL_METADATA_FILE \
        hasura-cli "$@" --endpoint "$MIGRATIONS_ENDPOINT"
}

if [ -z ${HASURA_GRAPHQL_MIGRATIONS_SERVER_TIMEOUT+x} ]; then
    log "migrations-startup" "server timeout is not set, defaulting to 30 seconds"
    HASURA_GRAPHQL_MIGRATIONS_SERVER_TIMEOUT=30
fi

# check whether a process is still running; a process that has exited but
# was not reaped yet is a zombie ("Z" state)
is_running() {
    [ -r "/proc/$1/stat" ] && [ "$(sed 's/.*) //' "/proc/$1/stat" | cut -c1)" != "Z" ]
}

# wait for a port to be ready
wait_for_port() {
    local PORT=$1
    log "migrations-startup" "waiting $HASURA_GRAPHQL_MIGRATIONS_SERVER_TIMEOUT for $PORT to be ready"
    for _ in $(seq 1 $HASURA_GRAPHQL_MIGRATIONS_SERVER_TIMEOUT);
    do
        nc -z localhost "$PORT" > /dev/null 2>&1 && log "migrations-startup" "port $PORT is ready" && return
        # the server exits if it cannot connect to the database on startup,
        # e.g. when the database container is still starting, so start it again
        if ! is_running "$PID"; then
            log "migrations-startup" "temporary server exited before $PORT was ready, restarting it"
            start_temp_server
        fi
        sleep 1
    done
    log "migrations-startup" "failed waiting for $PORT, try increasing HASURA_GRAPHQL_MIGRATIONS_SERVER_TIMEOUT (default: 30)" && exit 1
}

# start graphql engine with metadata api enabled. Disable event processing so
# the temporary server does not poll for / deliver event triggers, cron
# triggers, scheduled events or async actions while we apply migrations and
# metadata — this avoids competing with the migration workload for database
# resources and avoids sending events during migration. Unlike
# HASURA_GRAPHQL_DISABLE_EVENTING this keeps the eventing subsystem otherwise
# intact, so source catalog migrations still create the eventing catalog tables
# (required when applying metadata that defines event triggers on a fresh db).
start_temp_server() {
    HASURA_GRAPHQL_DATABASE_URL=$HASURA_GRAPHQL_MIGRATIONS_DATABASE_URL \
        HASURA_GRAPHQL_DISABLE_EVENT_PROCESSING=true \
        $HGE_BINARY serve --enabled-apis="metadata" \
                   --server-port=${HASURA_GRAPHQL_MIGRATIONS_SERVER_PORT}  &
    # store the pid to kill it later
    PID=$!
}

log "migrations-startup" "starting graphql engine temporarily on port $HASURA_GRAPHQL_MIGRATIONS_SERVER_PORT"
start_temp_server

# wait for port to be ready
wait_for_port $HASURA_GRAPHQL_MIGRATIONS_SERVER_PORT

# check if migration directory is set, default otherwise
if [ -z ${HASURA_GRAPHQL_MIGRATIONS_DIR+x} ]; then
    log "migrations-startup" "env var HASURA_GRAPHQL_MIGRATIONS_DIR is not set, defaulting to $DEFAULT_MIGRATIONS_DIR"
    HASURA_GRAPHQL_MIGRATIONS_DIR="$DEFAULT_MIGRATIONS_DIR"
fi

# check if metadata directory is set, default otherwise
if [ -z ${HASURA_GRAPHQL_METADATA_DIR+x} ]; then
    log "migrations-startup" "env var HASURA_GRAPHQL_METADATA_DIR is not set, defaulting to $DEFAULT_METADATA_DIR"
    HASURA_GRAPHQL_METADATA_DIR="$DEFAULT_METADATA_DIR"
fi

# a config v3 project keeps its metadata under a databases directory, which
# this image cannot apply (the server rejects it with: key "tables" not found)
if [ -d "$HASURA_GRAPHQL_METADATA_DIR/databases" ] && [ ! -f "$HASURA_GRAPHQL_METADATA_DIR/tables.yaml" ]; then
    log "migrations-apply" "metadata in $HASURA_GRAPHQL_METADATA_DIR is in the config v3 format, use the cli-migrations-v3 image to apply it"
    kill $PID
    exit 1
fi

# apply migrations if the directory exist
if [ -d "$HASURA_GRAPHQL_MIGRATIONS_DIR" ]; then
    log "migrations-apply" "applying migrations from $HASURA_GRAPHQL_MIGRATIONS_DIR"
    mkdir -p "$TEMP_PROJECT_DIR"
    cp -a "$HASURA_GRAPHQL_MIGRATIONS_DIR/." "$TEMP_PROJECT_DIR/migrations/"
    cd "$TEMP_PROJECT_DIR"
    echo "version: 2" > config.yaml
    echo "endpoint: $MIGRATIONS_ENDPOINT" >> config.yaml
    hasura_cli migrate apply
else
    log "migrations-apply" "directory $HASURA_GRAPHQL_MIGRATIONS_DIR does not exist, skipping migrations"
fi

# apply metadata if the directory exist
if [ -d "$HASURA_GRAPHQL_METADATA_DIR" ]; then
    rm -rf "$TEMP_PROJECT_DIR"
    log "migrations-apply" "applying metadata from $HASURA_GRAPHQL_METADATA_DIR"
    mkdir -p "$TEMP_PROJECT_DIR"
    cp -a "$HASURA_GRAPHQL_METADATA_DIR/." "$TEMP_PROJECT_DIR/metadata/"
    cd "$TEMP_PROJECT_DIR"
    echo "version: 2" > config.yaml
    echo "endpoint: $MIGRATIONS_ENDPOINT" >> config.yaml
    echo "metadata_directory: metadata" >> config.yaml
    hasura_cli metadata apply
else
    log "migrations-apply" "directory $HASURA_GRAPHQL_METADATA_DIR does not exist, skipping metadata"
fi

# kill graphql engine that we started earlier
log "migrations-shutdown" "killing temporary server"
kill $PID

# pass control to CMD
log "migrations-shutdown" "graphql-engine will now start in normal mode"
exec "$@"
