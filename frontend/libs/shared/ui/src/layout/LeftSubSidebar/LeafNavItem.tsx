import clsx from 'clsx';
import { ReactNode } from 'react';
import { To } from 'react-router';
import { RelativeLink } from '../../components';

export type LeftSidebarLeafNavItemProps = {
  isActive: boolean;
  children: ReactNode;
  to: To;
};

export const LeftSidebarLeafNavItem = ({
  isActive,
  children,
  to,
}: LeftSidebarLeafNavItemProps) => {
  return (
    <RelativeLink
      to={to}
      className={clsx(
        'block! w-full! rounded px-2 py-1 no-underline! transition-colors',
        isActive
          ? 'bg-(--accent-3) text-(--accent-11)!'
          : 'hover:bg-(--gray-3)',
      )}
      color={isActive ? 'indigo' : 'gray'}
      size="2"
      weight={isActive ? 'bold' : 'regular'}
    >
      {children}
    </RelativeLink>
  );
};
