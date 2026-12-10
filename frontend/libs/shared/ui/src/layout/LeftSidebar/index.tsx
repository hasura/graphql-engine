import clsx from 'clsx';
import { Separator } from '../../components';
import NavItem, { LeftSidebarNavItemProps } from './NavItem';

export type LeftSidebarProps = {
  className?: string;
  items: LeftSidebarNavItemProps[];
};

/**
 * Vertical nav for a console section. Nav headers keep their height; the item
 * that carries a sub-list (e.g. the tables tree) grows to its content and
 * shrinks to the remaining height, owning the single scroll region, so the
 * sidebar never shows nested scrollbars and the nav items after it stay
 * directly below the list. The outer overflow only kicks in on very short
 * viewports.
 */
export const LeftSidebar = ({ items, className }: LeftSidebarProps) => {
  return (
    <div
      className={clsx(
        'sidebar-scroll flex h-full min-h-0 flex-col overflow-y-auto overflow-x-hidden',
        className,
      )}
    >
      {items.map((item, i) => (
        <div
          key={`item-${i}`}
          className={clsx(
            item.children ? 'flex min-h-0 flex-initial flex-col' : 'shrink-0',
          )}
        >
          {i > 0 && <Separator size="4" />}
          <NavItem {...item} />
        </div>
      ))}
    </div>
  );
};
