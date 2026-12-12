import React from 'react';

/**
 * Fixed-height column (viewport minus the 64px top nav) that hosts a section's
 * left sidebar. It is a flex column so the sidebar inside can hand its spare
 * height to the one list that scrolls.
 */
export const LeftContainer: React.FC<{ children?: React.ReactNode }> = ({
  children,
}) => {
  return (
    <div
      id="nav-sidebar"
      className="sidebar-scroll flex flex-col overflow-y-auto overflow-x-hidden"
      style={{
        height: 'calc(100vh - 64px)',
      }}
    >
      {children}
    </div>
  );
};
