import React from 'react';
import { Analytics, REDACT_EVERYTHING } from '@hasura/shared/analytics';
import { Form } from '../Form';
import { useDocumentTitle } from '@hasura/shared/hooks';
import { useNavigate } from 'react-router';
import { CRON_TRIGGER, EVENTS_SERVICE_HEADING } from '@hasura/shared/types';
import { dataRoutes } from '@hasura/shared/utils';

import { PageTitle } from '@hasura/shared/ui';
const AddScheduledTrigger: React.FC = () => {
  useDocumentTitle(
    dataRoutes.getReactHelmetTitle(
      `Create ${CRON_TRIGGER}`,
      EVENTS_SERVICE_HEADING,
    ),
  );
  const navigate = useNavigate();

  return (
    <Analytics name="AddScheduledTrigger" {...REDACT_EVERYTHING}>
      <div>
        <PageTitle className="pb-4">Create a new cron trigger</PageTitle>
        <Form
          onSuccess={(triggerName?: string) => {
            navigate(`/events/cron/${triggerName}/modify`);
          }}
        />
      </div>
    </Analytics>
  );
};

export default AddScheduledTrigger;
