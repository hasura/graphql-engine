import '@testing-library/jest-dom/vitest';
import { act, fireEvent, render, screen } from '@testing-library/react';
import { Theme } from '@radix-ui/themes';
import { vi } from 'vitest';
import { DelayedDialog, Dialog } from './Dialog';
import { DestructiveDialog } from './DestructiveDialog';

describe('Dialog', () => {
  it('calls onClose when pressing Escape', () => {
    const onClose = vi.fn();

    render(
      <Theme>
        <Dialog title="Edit item" onClose={onClose}>
          <div>Dialog body</div>
        </Dialog>
      </Theme>,
    );

    fireEvent.keyDown(document, { key: 'Escape' });

    expect(onClose).toHaveBeenCalledTimes(1);
  });

  it('does not call onClose twice when both onClose and onOpenChange are provided', () => {
    const onClose = vi.fn();

    render(
      <Theme>
        <Dialog
          title="Edit item"
          onClose={onClose}
          onOpenChange={(open) => {
            if (!open) onClose();
          }}
        >
          <div>Dialog body</div>
        </Dialog>
      </Theme>,
    );

    fireEvent.keyDown(document, { key: 'Escape' });

    expect(onClose).toHaveBeenCalledTimes(1);
  });

  it('respects event.preventDefault() in onEscapeKeyDown', () => {
    const onClose = vi.fn();

    render(
      <Theme>
        <Dialog
          title="Edit item"
          onClose={onClose}
          onEscapeKeyDown={(event) => event.preventDefault()}
        >
          <div>Dialog body</div>
        </Dialog>
      </Theme>,
    );

    fireEvent.keyDown(document, { key: 'Escape' });

    expect(onClose).not.toHaveBeenCalled();
  });

  it('calls onClose on Escape in DestructiveDialog when not loading or disabled', () => {
    const onClose = vi.fn();

    const { rerender } = render(
      <Theme>
        <DestructiveDialog onClose={onClose} onConfirm={vi.fn()} loading>
          <div>Confirm delete</div>
        </DestructiveDialog>
      </Theme>,
    );

    fireEvent.keyDown(document, { key: 'Escape' });
    expect(onClose).not.toHaveBeenCalled();

    rerender(
      <Theme>
        <DestructiveDialog onClose={onClose} onConfirm={vi.fn()}>
          <div>Confirm delete</div>
        </DestructiveDialog>
      </Theme>,
    );

    fireEvent.keyDown(document, { key: 'Escape' });
    expect(onClose).toHaveBeenCalledTimes(1);
  });
});

describe('DelayedDialog', () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });

  afterEach(() => {
    vi.runOnlyPendingTimers();
    vi.useRealTimers();
  });

  it('renders its children only after the delay elapses', () => {
    render(
      <Theme>
        <DelayedDialog delay={100} title="Delayed">
          <div>delayed content</div>
        </DelayedDialog>
      </Theme>,
    );

    expect(screen.queryByText('delayed content')).not.toBeInTheDocument();

    act(() => {
      vi.advanceTimersByTime(50);
    });
    expect(screen.queryByText('delayed content')).not.toBeInTheDocument();

    act(() => {
      vi.advanceTimersByTime(50);
    });
    expect(screen.getByText('delayed content')).toBeInTheDocument();
  });

  it('shows the children once and does not re-mount them on further timers', () => {
    const renderSpy = vi.fn();
    const Child = () => {
      renderSpy();
      return <div>delayed content</div>;
    };

    render(
      <Theme>
        <DelayedDialog delay={100} title="Delayed">
          <Child />
        </DelayedDialog>
      </Theme>,
    );

    expect(renderSpy).not.toHaveBeenCalled();

    act(() => {
      vi.advanceTimersByTime(100);
    });

    expect(screen.getByText('delayed content')).toBeInTheDocument();
    const callsAfterShow = renderSpy.mock.calls.length;
    expect(callsAfterShow).toBeGreaterThan(0);

    // no additional timer should re-render/re-mount the children
    act(() => {
      vi.advanceTimersByTime(1000);
    });
    expect(renderSpy.mock.calls.length).toBe(callsAfterShow);
  });
});
