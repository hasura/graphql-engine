import { Outlet } from 'react-router';
import { LeftContainer, PageContainer } from '@hasura/shared/ui';
import LegacyDataSidebar from '../DataSidebar/LegacyDataSidebar';

const DataPageContainer = () => {
  const leftContainer = (
    <LeftContainer>
      <LegacyDataSidebar />
    </LeftContainer>
  );

  return (
    <PageContainer leftContainer={leftContainer}>
      <Outlet />
    </PageContainer>
  );
};

export default DataPageContainer;
