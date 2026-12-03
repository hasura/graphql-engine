import { useAuthFetchJson } from '@hasura/shared/hooks';
import { useMetadataMigrationMutation } from '@hasura/metadata/api';
import { sendInitialDBStateTelemetry } from './telemetry';
import { useAppContext } from '@hasura/shared/context';

export const useConnectNeonPostgresSource = () => {
  const { endpoints } = useAppContext();
  const fetchJson = useAuthFetchJson();

  return useMetadataMigrationMutation<
    Record<string, any>,
    {
      envVar: string;
      dataSourceName: string;
    }
  >(
    async ({ envVar, dataSourceName }) => {
      const databaseURL = { from_env: envVar.trim() };
      const name = dataSourceName.trim();

      return {
        type: 'pg_add_source',
        args: {
          name,
          configuration: {
            connection_info: {
              database_url: databaseURL,
            },
          },
        },
      };
    },
    {
      onSuccess: (_, variables) => {
        // send DB initial state to telemetry
        sendInitialDBStateTelemetry(endpoints, fetchJson, {
          name: variables.dataSourceName.trim(),
          kind: 'postgres',
        });
      },
    },
  );
};
