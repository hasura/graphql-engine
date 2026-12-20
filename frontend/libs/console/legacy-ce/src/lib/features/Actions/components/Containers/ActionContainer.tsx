import React from 'react';
import { useNavigate } from 'react-router';
import actionTabs from './actionTabs';
import { BreadcrumbItem, Tabs, PageHeader } from '@hasura/shared/ui';
import { useCurrentActionContext } from '../../context';
import { dataRoutes } from '@hasura/shared/utils';

type Props = {
  tabName: string;
  children: React.ReactNode;
};

const ActionContainer = ({ tabName, children }: Props) => {
  const navigate = useNavigate();
  const { currentAction } = useCurrentActionContext();
  const actionName = currentAction.name;

  const breadCrumbs: BreadcrumbItem[] = [
    {
      title: 'Actions',
      url: `${dataRoutes.manageActions}/actions`,
    },
    {
      title: actionName,
      url: dataRoutes.manageAction(actionName, 'modify'),
    },
    {
      title: tabName,
    },
  ];

  return (
    <div>
      <PageHeader breadcrumbs={breadCrumbs} title={actionName} />
      <Tabs
        value={tabName}
        onValueChange={(newTab) =>
          navigate(dataRoutes.manageAction(actionName, newTab))
        }
        items={Object.entries(actionTabs).map(([value, { display_text }]) => ({
          value,
          label: display_text,
          content:
            value === tabName ? <div className="mt-4">{children}</div> : null,
        }))}
      />
    </div>
  );
};

export default ActionContainer;
