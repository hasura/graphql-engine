import React from 'react';
import { Link } from 'react-router';
import { Flex, Skeleton } from '@radix-ui/themes';
import { Button, Text } from '../../components';
import clsx from 'clsx';

interface Props extends React.ComponentProps<'div'> {
  className?: string;
  contentClassName?: string;
  loading?: boolean;
  showAddBtn: boolean;
  searchInput: React.ReactNode;
  heading: React.ReactNode;
  addLink: string;
  addLabel: string;
  addTestString: string;
  childListTestString: string;
  /* padding addBtn override the default "create" button
  e.g. for action creation in pro console we pass the dropdown button to choose between
  action form and import from OpenAPI
  */
  addBtn?: React.ReactNode;
  children?: React.ReactNode;
}

export const LeftSubSidebar: React.FC<Props> = ({
  className,
  contentClassName,
  loading = false,
  showAddBtn,
  searchInput,
  heading,
  addLink,
  addLabel,
  addTestString,
  children,
  childListTestString,
  addBtn,
}) => {
  const getAddButton = () => {
    if (showAddBtn) {
      return (
        <div>
          <Link to={addLink}>
            <Button size="1" mode="default" data-test={addTestString}>
              {addLabel}
            </Button>
          </Link>
        </div>
      );
    }

    return null;
  };

  return (
    <div className={clsx('flex min-h-0 flex-initial flex-col', className)}>
      <div className="px-4 my-3 shrink-0">{searchInput}</div>
      <Flex className="px-4 shrink-0" gap="2" justify="between" align="center">
        <Text size="2" weight="bold">
          {heading}
        </Text>
        {addBtn ?? getAddButton()}
      </Flex>
      <div
        className={clsx(
          // The list is the sidebar's one scroll region: it grows to its content
          // and shrinks to the height the headers leave (min 8rem before the
          // outer nav scrolls), so the nav items below stay right under it.
          'sidebar-scroll sidebar-scroll-list pl-4 pr-2 mt-2 pb-4 min-h-32 flex-initial overflow-y-auto overflow-x-hidden',
          contentClassName,
        )}
        data-test={childListTestString}
      >
        <Skeleton loading={loading}>{children}</Skeleton>
      </div>
    </div>
  );
};
