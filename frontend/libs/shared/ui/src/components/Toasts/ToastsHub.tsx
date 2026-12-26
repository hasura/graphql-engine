import { createPortal } from 'react-dom';
import { Theme } from '@radix-ui/themes';
import { resolveValue, useToaster } from 'react-hot-toast/headless';

export const TOASTS_HUB_DATA_ATTR = 'data-hasura-toast-hub';

export const ToastsHub = ({ className = '' }: { className?: string }) => {
  const { toasts, handlers } = useToaster();
  const { startPause, endPause, calculateOffset, updateHeight } = handlers;

  // Radix's root `<Theme>` sets `position: relative; z-index: 0;` via
  // `.radix-themes[data-is-root-theme='true']`, which traps any fixed descendant
  // in a stacking context below `Dialog.Portal` / `AlertDialog.Portal` (which
  // mount directly on `document.body`). Portaling into `document.body` inside a
  // nested `<Theme asChild>` escapes the root stacking context while preserving
  // Radix theme tokens and appearance without creating a second root theme
  // (`data-is-root-theme="false"`, `data-has-background="false"`).
  const hub = (
    <Theme asChild>
      <div
        className={className}
        {...{ [TOASTS_HUB_DATA_ATTR]: 'true' }}
        style={{
          position: 'fixed',
          top: 12,
          right: 10,
          zIndex: 9997,
        }}
        onMouseEnter={startPause}
        onMouseLeave={endPause}
      >
        {toasts.map((toast) => {
          const offset = calculateOffset(toast, {
            reverseOrder: false,
            gutter: 10,
          });

          const ref = (el: HTMLDivElement) => {
            if (el && typeof toast.height !== 'number') {
              setTimeout(() => {
                const height = el.getBoundingClientRect().height;
                updateHeight(toast.id, height);
              });
            }
          };

          return (
            <div
              key={toast.id}
              ref={ref}
              style={{
                position: 'absolute',
                transition: 'all 0.3s ease-out',
                opacity: toast.visible ? 1 : 0,
                pointerEvents: toast.visible ? 'all' : 'none',
                transform: `translate(-100%, ${offset}px)`,
                zIndex: toast.visible ? 9999 : 9998,
              }}
              {...toast.ariaProps}
            >
              {resolveValue(toast.message, toast)}
            </div>
          );
        })}
      </div>
    </Theme>
  );

  if (typeof document === 'undefined') {
    return hub;
  }

  return createPortal(hub, document.body);
};
