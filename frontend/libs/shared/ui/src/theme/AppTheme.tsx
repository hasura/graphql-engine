import { ReactNode } from 'react';
import { Theme } from '@radix-ui/themes';
import { ToastsHub } from '../components';
import { ThemeProvider, useAppearance } from './ThemeProvider';

import 'react-datepicker/dist/react-datepicker.css';
import './theme.css';
import './date-input.css';

const AppThemeBody = ({ children }: { children?: ReactNode }) => {
  const { appearance } = useAppearance();

  return (
    <Theme
      id="hasura-theme"
      accentColor="indigo"
      radius="small"
      scaling="95%"
      appearance={appearance}
    >
      {children}
      {/* ToastsHub is mounted inside the root Theme's React tree so its nested
          `<Theme asChild>` inherits appearance and Radix tokens via context
          without becoming a second root Theme (`data-is-root-theme="false"`),
          while portaling its DOM node to `document.body` so it paints above
          Radix Dialog / AlertDialog portals. */}
      <ToastsHub />
    </Theme>
  );
};

export const AppTheme = ({ children }: { children?: ReactNode }) => {
  return (
    <ThemeProvider>
      <AppThemeBody>{children}</AppThemeBody>
    </ThemeProvider>
  );
};
