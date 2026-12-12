import React from 'react';
import { useDocumentTitle } from '@hasura/shared/hooks';
import { Flex, Box, FlexProps } from '@radix-ui/themes';
import { Separator } from '../components';

type PageContainerProps = FlexProps & {
  helmet?: string;
  leftContainer: React.ReactNode;
};

export const PageContainer: React.FC<PageContainerProps> = ({
  helmet,
  leftContainer,
  children,
  ...rest
}) => {
  useDocumentTitle(helmet);

  return (
    <Flex {...rest}>
      <Box className="w-1/5 h-full">{leftContainer}</Box>
      {/* Stretch to the row instead of 100vh, which added the 64px nav
          height again and made every page scroll the document. */}
      <Separator
        orientation="vertical"
        size="4"
        className="h-auto! self-stretch"
      />
      {/* The content pane scrolls on its own so the sidebar stays in view. */}
      <Box className="w-4/5 h-[calc(100vh-64px)] overflow-y-auto">
        {children}
      </Box>
    </Flex>
  );
};
