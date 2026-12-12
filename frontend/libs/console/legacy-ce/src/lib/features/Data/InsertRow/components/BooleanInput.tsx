import { Switch } from '@hasura/shared/ui';
import { SwitchProps, Flex } from '@radix-ui/themes';
import clsx from 'clsx';
import { useState } from 'react';

type BooleanInputProps = SwitchProps & { initialValue?: boolean };

export const BooleanInput: React.FC<BooleanInputProps> = ({
  name,
  checked,
  onCheckedChange,
  initialValue,
}) => {
  const [value, setValue] = useState(initialValue ?? checked);
  return (
    <div className="block w-full">
      <Flex align="center" gap="3" className="min-h-(--space-6)">
        <label
          htmlFor={name}
          className={clsx(
            'cursor-pointer text-sm',
            !value ? 'font-medium text-(--gray-12)' : 'text-(--gray-a10)',
          )}
        >
          false
        </label>
        <Switch
          value={value}
          id={name}
          onChange={(isChecked) => {
            setValue(isChecked);
            if (onCheckedChange) {
              onCheckedChange(isChecked);
            }
          }}
        />
        <label
          htmlFor={name}
          className={clsx(
            'cursor-pointer text-sm',
            value ? 'font-medium text-(--gray-12)' : 'text-(--gray-a10)',
          )}
        >
          true
        </label>
      </Flex>
    </div>
  );
};
