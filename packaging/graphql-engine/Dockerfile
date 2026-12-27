ARG BASE_IMAGE
FROM ${BASE_IMAGE}

ARG HGE_BINARY_NAME=graphql-engine
ENV HGE_BINARY ${HGE_BINARY_NAME}

COPY rootfs/bin/ /bin/
COPY rootfs/srv/ /srv/

# Use exec so the server runs as PID 1 and receives SIGTERM directly instead
# of /bin/sh swallowing termination signals during container shutdown.
CMD ["sh", "-c", "exec \"${HGE_BINARY}\" serve"]
