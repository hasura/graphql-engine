import React from 'react';
import { Flex } from '@radix-ui/themes';
import { SelectPermissionSectionHeader } from './SelectPermissionSectionHeader';
import { getPermissionCheckboxState } from './utils';
import { RootKeyValues } from './RootFieldPermissions';
import { PermissionRootTypes } from './types';
import { CheckboxGroup } from '@hasura/shared/ui';
import { Controller, useFormContext } from 'react-hook-form';

type Props = {
  onToggleAll: () => void;
  permissionFields: NonNullable<PermissionRootTypes>;
  description: React.ReactElement<any>;
  hasEnabledAggregations: boolean;
  hasSelectedPrimaryKeys: boolean;
  name: RootKeyValues;
  isSubscriptionStreamingEnabled: boolean;
};

export const SelectPermissionsRow: React.FC<Props> = ({
  name,
  onToggleAll,
  permissionFields,
  description,
  hasEnabledAggregations,
  hasSelectedPrimaryKeys,
  isSubscriptionStreamingEnabled,
}) => {
  const { control } = useFormContext();
  const options = permissionFields.map((permission) => ({
    label: permission,
    value: permission,
    ...getPermissionCheckboxState({
      permission,
      hasEnabledAggregations,
      hasSelectedPrimaryKeys,
      isSubscriptionStreamingEnabled,
    }),
  }));

  return (
    <div className="my-4">
      <SelectPermissionSectionHeader
        onToggle={onToggleAll}
        text={description}
      />
      <Flex className="mt-2">
        <Controller
          name={name}
          control={control}
          render={({ field }) => (
            <CheckboxGroup
              {...field}
              orientation="horizontal"
              options={options}
              // Display unrestricted roots without materializing them in form state.
              // Saving an untouched side must keep its metadata key omitted.
              value={
                field.value ??
                options
                  .filter((option) => !option.disabled)
                  .map((option) => option.value)
              }
            />
          )}
        />
      </Flex>
    </div>
  );
};
