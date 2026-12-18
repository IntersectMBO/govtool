import { ReactNode } from "react";
import { render, screen } from "@testing-library/react";
import { FormProvider, useForm, useFormContext } from "react-hook-form";
import { describe, expect, it, vi } from "vitest";

import { GovernanceActionType } from "@/types/governanceAction";

import { ReviewCreatedGovernanceAction } from "./ReviewCreatedGovernanceAction";

vi.mock("@/hooks/forms/useCreateGovernanceActionForm", () => ({
  useCreateGovernanceActionForm: () => {
    const { getValues } = useFormContext();
    return { getValues };
  },
}));

vi.mock("@/components/molecules/CenteredBoxBottomButtons", () => ({
  CenteredBoxBottomButtons: () => null,
}));

const Harness = ({ children }: { children: ReactNode }) => {
  const methods = useForm({
    defaultValues: {
      governance_action_type: GovernanceActionType.TreasuryWithdrawals,
      title: "Liquidity",
      abstract: "Deploy 9,000,000 ada.",
      receivingAddress: "stake1u8vadh7hzuganqempk7kqu7e9dktl6pappdg5clr8q5dn5c98w6yj",
      amount: "9000000",
    },
  });
  return <FormProvider {...methods}>{children}</FormProvider>;
};

describe("ReviewCreatedGovernanceAction", () => {
  it("shows a treasury withdrawal's amount in ada, with its unit", () => {
    render(
      <Harness>
        <ReviewCreatedGovernanceAction setStep={() => {}} />
      </Harness>,
    );
    expect(screen.getByTestId("governance-action-amount-content")).toHaveTextContent(
      "₳ 9,000,000",
    );
  });
});
