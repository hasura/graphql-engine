import { To } from 'react-router';
import { Button, Text } from '@radix-ui/themes';
import clsx from 'clsx';
import { RelativeLink } from '../../components/link';

export type LeftSidebarNavItemProps = {
  isActive: boolean;
  label: React.ReactNode;
  to: To;
  children?: React.ReactNode;
};

const NavItem = ({
  isActive,
  label,
  children,
  to,
}: LeftSidebarNavItemProps) => {
  return (
    <div
      role="presentation"
      className={clsx(children && 'flex min-h-0 flex-initial flex-col')}
    >
      <RelativeLink className="block shrink-0" to={to}>
        <Button
          color={isActive ? 'indigo' : 'gray'}
          variant="soft"
          size="2"
          className={clsx({
            'w-full! justify-start! text-left! h-9! px-4!': true,
          })}
          radius="none"
        >
          <Text size="2" weight={isActive ? 'bold' : 'medium'}>
            {label}
          </Text>
        </Button>
      </RelativeLink>
      {children}
    </div>
  );
};

export default NavItem;
