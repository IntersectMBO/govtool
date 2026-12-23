import { ReactNode } from "react";
import { render, screen } from "@testing-library/react";
import { FormProvider, useForm, useFormContext } from "react-hook-form";
import { describe, expect, it, vi } from "vitest";

import { GovernanceActionType } from "@/types/governanceAction";

import { CreateGovernanceActionForm } from "./CreateGovernanceActionForm";

vi.mock("@/hooks/forms/useCreateGovernanceActionForm", () => ({
  useCreateGovernanceActionForm: () => {
    const { control, formState, getValues, register, reset, watch } = useFormContext();
    return { control, errors: formState.errors, getValues, register, reset, watch };
  },
}));

vi.mock("@/context/featureFlag", () => ({
  useFeatureFlag: () => ({ isCip179Enabled: false }),
}));

vi.mock("@/components/molecules/CenteredBoxBottomButtons", () => ({
  CenteredBoxBottomButtons: () => null,
}));

const Harness = ({ children, type }: { children: ReactNode; type: GovernanceActionType }) => {
  const methods = useForm({
    defaultValues: { governance_action_type: type, references: [{ uri: "" }] },
  });
  return <FormProvider {...methods}>{children}</FormProvider>;
};

describe("CreateGovernanceActionForm", () => {
  // The amount sets its own id; the others take theirs from their label.
  it.each([
    [
      GovernanceActionType.TreasuryWithdrawals,
      ["title-input", "abstract-input", "receiving-address-input", "amount-input", "link-1-input"],
    ],
    [GovernanceActionType.NewCommittee, ["title-input", "numerator-input", "denominator-input"]],
  ])("gives every field of a %s action its test id", (type, ids) => {
    render(
      <Harness type={type}>
        <CreateGovernanceActionForm setStep={() => {}} />
      </Harness>,
    );
    ids.forEach((id) => expect(screen.getByTestId(id)).toBeInTheDocument());
  });
});
