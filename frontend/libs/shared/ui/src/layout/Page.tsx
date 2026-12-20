import React from 'react';
import clsx from 'clsx';
import { Flex, Heading, type HeadingProps } from '@radix-ui/themes';
import { Breadcrumbs, type BreadcrumbItem } from '../components/Breadcrumbs';
import { Text } from '../components/typography';

/**
 * Console page layout primitives.
 *
 * Every right-hand console screen follows one structure:
 *
 *   <PageContent>                       px-6 py-5 — the only page padding
 *     <PageHeader breadcrumbs title description actions aside />
 *     <PageSection title description>…</PageSection>
 *   </PageContent>
 *
 * Type scale: page title = Heading size 5 (h1), section title = Heading
 * size 3 (h2). Descriptions are muted Text size 2, capped at a readable
 * measure. Page-level actions are size 2 buttons; row actions are size 1.
 */

export const PageContent = ({
  className,
  children,
  ...rest
}: React.HTMLAttributes<HTMLDivElement>) => (
  <div className={clsx('px-6 py-5', className)} {...rest}>
    {children}
  </div>
);

export const PageTitle = ({ as = 'h1', size = '5', ...rest }: HeadingProps) => (
  <Heading as={as} size={size} {...rest} />
);

export type PageHeaderProps = {
  /** Page title; anything but a React element is wrapped in `<PageTitle>`. */
  title: React.ReactNode;
  breadcrumbs?: BreadcrumbItem[];
  /** Muted one-paragraph description rendered under the title row. */
  description?: React.ReactNode;
  /** Element rendered before the title (e.g. a schema switcher). */
  leading?: React.ReactNode;
  /** Primary actions, rendered inline right after the title. */
  actions?: React.ReactNode;
  /** Secondary controls, pushed to the right edge of the title row. */
  aside?: React.ReactNode;
  className?: string;
  'data-testid'?: string;
};

export const PageHeader = ({
  title,
  breadcrumbs,
  description,
  leading,
  actions,
  aside,
  className,
  'data-testid': testId,
}: PageHeaderProps) => (
  <Flex
    direction="column"
    gap="2"
    className={clsx('mb-4', className)}
    data-testid={testId}
  >
    {breadcrumbs?.length ? <Breadcrumbs items={breadcrumbs} /> : null}
    <Flex align="center" gap="3" wrap="wrap" className="min-h-8">
      {leading}
      {React.isValidElement(title) ? title : <PageTitle>{title}</PageTitle>}
      {actions ? (
        <Flex align="center" gap="2">
          {actions}
        </Flex>
      ) : null}
      {aside ? (
        <Flex align="center" gap="2" className="ml-auto">
          {aside}
        </Flex>
      ) : null}
    </Flex>
    {description ? (
      <Text as="div" color="gray" className="max-w-3xl">
        {description}
      </Text>
    ) : null}
  </Flex>
);

export type PageSectionProps = {
  title?: React.ReactNode;
  description?: React.ReactNode;
  /** Inline controls after the title (e.g. a tooltip or small button). */
  actions?: React.ReactNode;
  className?: string;
  children?: React.ReactNode;
};

export const PageSection = ({
  title,
  description,
  actions,
  className,
  children,
}: PageSectionProps) => (
  <section className={clsx('mb-6 last:mb-0', className)}>
    {title || description ? (
      <Flex direction="column" gap="1" className="mb-3">
        {title ? (
          <Flex align="center" gap="2">
            {typeof title === 'string' ? (
              <Heading as="h2" size="3">
                {title}
              </Heading>
            ) : (
              title
            )}
            {actions}
          </Flex>
        ) : null}
        {description ? (
          <Text as="div" color="gray" className="max-w-3xl">
            {description}
          </Text>
        ) : null}
      </Flex>
    ) : null}
    {children}
  </section>
);
