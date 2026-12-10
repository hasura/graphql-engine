import React from 'react';
import { useNavigate } from 'react-router';
import { BreadcrumbItem, Tabs as UiTabs, PageHeader } from '@hasura/shared/ui';

const tabInfo = {
  details: {
    display_text: 'Details',
  },
  modify: {
    display_text: 'Modify',
  },
  permissions: {
    display_text: 'Permissions',
  },
  relationships: {
    display_text: 'Relationships',
  },
};

interface TabsProps {
  breadCrumbs: BreadcrumbItem[];
  heading: React.ReactNode;
  currentTab: string;
  baseUrl: string;
}

export const Tabs = ({
  breadCrumbs,
  heading,
  currentTab,
  baseUrl,
}: TabsProps) => {
  const navigate = useNavigate();

  return (
    <div>
      <PageHeader breadcrumbs={breadCrumbs} title={heading} />
      <UiTabs
        value={currentTab}
        onValueChange={(newTab) => navigate(`${baseUrl}/${newTab}`)}
        items={Object.entries(tabInfo).map(([value, info]) => ({
          value,
          label: info.display_text,
          content: null,
        }))}
      />
    </div>
  );
};
