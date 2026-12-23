import { forwardRef, useCallback, useImperativeHandle, useRef } from "react";
import { Box } from "@mui/material";

import {
  FormErrorMessage,
  FormHelpfulText,
  Input as InputBase,
  Typography,
} from "@atoms";
import { testIdFromLabel } from "@/utils";

import { InputFieldProps } from "./types";

export const Input = forwardRef<HTMLInputElement, InputFieldProps>(
  (
    {
      dataTestId,
      errorDataTestId,
      errorMessage,
      errorStyles,
      helpfulTextDataTestId,
      helpfulText,
      helpfulTextStyle,
      label,
      labelStyles,
      layoutStyles,
      onBlur,
      onFocus,
      ...rest
    },
    ref,
  ) => {
    const inputRef = useRef<HTMLInputElement>(null);

    const handleFocus = useCallback((e: React.FocusEvent<HTMLInputElement>) => {
      onFocus?.(e);
      inputRef.current?.focus();
    }, []);

    // The Input atom owns onBlur (it forwards it to the <input> and calls it
    // from its own imperative blur), so this only delegates.
    const handleBlur = useCallback((e: React.FocusEvent<HTMLInputElement>) => {
      (
        inputRef.current?.blur as
          | ((event?: React.FocusEvent<HTMLInputElement>) => void)
          | undefined
      )?.(e);
    }, []);

    useImperativeHandle(
      ref,
      () =>
        ({
          focus: handleFocus,
          blur: handleBlur,
          ...inputRef.current,
        } as unknown as HTMLInputElement),
      [handleBlur, handleFocus],
    );

    return (
      <Box sx={{ width: "100%", ...layoutStyles }}>
        {label && (
          <Typography
            fontWeight={400}
            sx={{ mb: 0.5 }}
            variant="body2"
            {...labelStyles}
          >
            {label}
          </Typography>
        )}
        <InputBase
          dataTestId={
            dataTestId ?? `${label && `${testIdFromLabel(label)}-`}input`
          }
          errorMessage={errorMessage}
          onBlur={onBlur}
          {...rest}
          ref={inputRef}
        />
        <FormHelpfulText
          dataTestId={helpfulTextDataTestId}
          helpfulText={helpfulText}
          helpfulTextStyle={helpfulTextStyle}
        />
        <FormErrorMessage
          dataTestId={errorDataTestId}
          errorMessage={errorMessage}
          errorStyles={errorStyles}
        />
      </Box>
    );
  },
);
