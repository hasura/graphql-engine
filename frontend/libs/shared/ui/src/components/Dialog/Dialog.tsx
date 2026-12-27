import { IconTooltip } from '../Tooltip';
import { Flex, Dialog as ThemeDialog } from '@radix-ui/themes';
import clsx from 'clsx';
import React, { ReactElement, useEffect, useState } from 'react';
import { RxCross2 } from 'react-icons/rx';
import DialogFooter, { FooterProps } from './DialogFooter';
import { IconButton } from '../Button';
import { Separator } from '../Separator';
import { TOASTS_HUB_DATA_ATTR } from '../Toasts/ToastsHub';

/**
 * Checks whether an outside-interaction event originated inside `ToastsHub`.
 * Because `ToastsHub` portals into `document.body` alongside Radix Dialogs,
 * interacting with a toast (e.g. dismissing it) would otherwise be treated by
 * Radix's `DismissableLayer` as an outside click that closes the open Dialog.
 */
const isEventInsideToastsHub = (event: { target: EventTarget | null }) =>
  event.target instanceof Element &&
  Boolean(event.target.closest(`[${TOASTS_HUB_DATA_ATTR}]`));

type DialogSize = 'sm' | 'md' | 'lg' | 'xl' | 'xxl' | 'xxxl' | 'max';

const dialogSizing: Record<DialogSize, string> = {
  sm: '36rem',
  md: '42rem',
  lg: '48rem',
  xl: '56rem',
  xxl: '64rem',
  xxxl: '72rem',
  max: '100%',
};

export type DialogProps = Omit<ThemeDialog.RootProps, 'children'> & {
  className?: string;
  children: React.ReactNode | (() => React.ReactNode);
  title?: React.ReactNode;
  titleTooltip?: string;
  description?: React.ReactNode;
  onClose?: () => void;
  onEscapeKeyDown?: ThemeDialog.ContentProps['onEscapeKeyDown'];
  footer?: FooterProps | ReactElement<any>;
  size?: DialogSize;
  separator?: boolean;
  // provides a way to add styles to the div wrapping the
  contentContainer?: {
    className?: string;
  };
};

export const Dialog = React.forwardRef<HTMLDivElement, DialogProps>(
  (
    {
      className,
      children,
      title,
      titleTooltip,
      description,
      onClose,
      onEscapeKeyDown,
      footer,
      size = 'md',
      contentContainer,
      open = true,
      separator,
      onOpenChange,
      ...rootProps
    },
    ref,
  ) => {
    const handleEscapeKeyDown: NonNullable<
      ThemeDialog.ContentProps['onEscapeKeyDown']
    > = (event) => {
      onEscapeKeyDown?.(event);
      // Radix's `onEscapeKeyDown` fires before `onOpenChange(false)`.
      // Call `onClose` here only when `onOpenChange` is not provided so callers
      // that already bridge `onOpenChange={(open) => !open && onClose()}` do
      // not have `onClose` invoked twice, while dialogs that only pass
      // `onClose` (the majority of callers) can still be dismissed with ESC.
      if (!event.defaultPrevented && !onOpenChange && onClose) {
        onClose();
      }
    };

    return (
      <ThemeDialog.Root open={open} onOpenChange={onOpenChange} {...rootProps}>
        <ThemeDialog.Content
          ref={ref}
          maxWidth={dialogSizing[size]}
          className={clsx('flex flex-col overflow-hidden', className)}
          onEscapeKeyDown={handleEscapeKeyDown}
          onPointerDownOutside={(event) => {
            if (isEventInsideToastsHub(event)) {
              event.preventDefault();
            }
          }}
          onInteractOutside={(event) => {
            if (isEventInsideToastsHub(event)) {
              event.preventDefault();
            }
          }}
        >
          {!!title && (
            <ThemeDialog.Title
              size="4"
              mb="4"
              className={clsx(onClose && 'pr-10')}
            >
              <Flex align="center" gap="2">
                {title}
                {!!titleTooltip && <IconTooltip message={titleTooltip} />}
              </Flex>
              {Boolean(separator) && <Separator size="4" className="mt-4" />}
            </ThemeDialog.Title>
          )}
          {!!description && (
            <ThemeDialog.Description size="2" color="gray" mb="4">
              {description}
            </ThemeDialog.Description>
          )}
          {/* the body scrolls, so the title and footer stay in view */}
          <div
            className={clsx(
              'min-h-0 flex-1 overflow-y-auto -mx-1 px-1',
              contentContainer?.className,
            )}
          >
            {typeof children === 'function' ? children() : children}
          </div>
          {!footer ? null : React.isValidElement(footer) ? (
            footer
          ) : (
            <DialogFooter {...footer} />
          )}
          {/* last in the DOM so focus opens on the first field, not on close */}
          {onClose && (
            <div className="absolute right-4 top-4 z-10">
              <ThemeDialog.Close onClick={onClose}>
                <IconButton
                  aria-label="Close"
                  color="gray"
                  variant="ghost"
                  size="2"
                  className="m-0"
                >
                  <RxCross2 className="w-4 h-4" />
                </IconButton>
              </ThemeDialog.Close>
            </div>
          )}
        </ThemeDialog.Content>
      </ThemeDialog.Root>
    );
  },
);

export const DelayedDialog = ({
  delay = 100,
  children,
  ...props
}: DialogProps & {
  delay?: number;
}) => {
  const [visible, setVisible] = useState(false);

  useEffect(() => {
    const timer = setTimeout(() => {
      setVisible(true);
    }, delay);
    return () => clearTimeout(timer);
  }, [delay]);

  return <Dialog {...props}>{visible ? children : null}</Dialog>;
};

export { DialogFooter };
