import { Tabs, PageHeader } from '@hasura/shared/ui';
import { Analytics, REDACT_EVERYTHING } from '@hasura/shared/analytics';
import { dataRoutes } from '@hasura/shared/utils';

const CustomTypesContainer = ({ children, tabName }) => {
  const breadCrumbs = [
    {
      title: 'Actions',
      url: dataRoutes.manageActions,
    },
    {
      title: 'Types',
      url: dataRoutes.manageAction('types'),
    },
    {
      title: tabName,
    },
  ];

  return (
    <Analytics name="CustomTypesContainer" {...REDACT_EVERYTHING}>
      <div>
        <PageHeader breadcrumbs={breadCrumbs} title="Custom Types" />
        <Tabs
          value={tabName}
          items={[{ value: 'manage', label: 'Manage', content: null }]}
        />
        <div className="pt-6">{children}</div>
      </div>
    </Analytics>
  );
};

export default CustomTypesContainer;
