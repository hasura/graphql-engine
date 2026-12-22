import '@testing-library/jest-dom/vitest';
import { act, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { vi } from 'vitest';
import { AppTheme } from '../../theme';
import { Dialog } from '../Dialog';
import { dismissAllToasts, hasuraToast } from './hasuraToast';
import { TOASTS_HUB_DATA_ATTR } from './ToastsHub';

describe('ToastsHub portal & Dialog stacking', () => {
  afterEach(() => {
    act(() => {
      dismissAllToasts();
    });
  });

  it('portals ToastsHub directly under document.body as a non-root Radix Theme', () => {
    render(
      <AppTheme>
        <div data-testid="app-body">App</div>
      </AppTheme>,
    );

    const rootTheme = document.getElementById('hasura-theme');
    const hub = document.querySelector(`[${TOASTS_HUB_DATA_ATTR}]`);

    expect(rootTheme).toHaveAttribute('data-is-root-theme', 'true');
    expect(hub).not.toBeNull();
    // Portaled outside the root Theme's `z-index: 0` stacking context
    expect(hub?.parentElement).toBe(document.body);
    expect(rootTheme?.contains(hub)).toBe(false);
    // Preserves Radix theme styling without creating a second root theme
    expect(hub).toHaveClass('radix-themes');
    expect(hub).toHaveAttribute('data-is-root-theme', 'false');
    expect(hub).toHaveAttribute('data-has-background', 'false');
    expect(hub).toHaveStyle({ position: 'fixed', zIndex: '9997' });
  });

  it('keeps an open Dialog open when interacting with a toast', async () => {
    const onOpenChange = vi.fn();
    render(
      <AppTheme>
        <Dialog title="Edit item" open onOpenChange={onOpenChange}>
          <div>Dialog body</div>
        </Dialog>
      </AppTheme>,
    );

    act(() => {
      hasuraToast({
        type: 'error',
        title: 'Save failed',
        message: 'Validation error',
      });
    });

    const toast = await screen.findByTestId('notification');
    expect(toast).toBeInTheDocument();

    const user = userEvent.setup();
    await user.click(toast);

    expect(onOpenChange).not.toHaveBeenCalledWith(false);
    expect(screen.getByText('Dialog body')).toBeInTheDocument();
  });
});
