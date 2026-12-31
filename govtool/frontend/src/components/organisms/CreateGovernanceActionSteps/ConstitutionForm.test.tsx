import { ReactNode } from "react";
import { fireEvent, render, screen } from "@testing-library/react";
import { FormProvider, useForm, useFormContext } from "react-hook-form";
import { MemoryRouter } from "react-router";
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

const Harness = ({ children }: { children: ReactNode }) => {
  const methods = useForm({
    defaultValues: {
      governance_action_type: GovernanceActionType.NewConstitution,
      references: [{ uri: "" }],
      title: "Title",
      abstract: "Abstract",
      motivation: "Motivation",
      rationale: "Rationale",
      prevGovernanceActionHash: "ab".repeat(32),
      prevGovernanceActionIndex: "0",
      constitutionUrl: "https://example.com/constitution.txt",
      constitutionHash: "cd".repeat(32),
      scriptHash: "",
    },
  });
  return (
    <MemoryRouter>
      <FormProvider {...methods}>{children}</FormProvider>
    </MemoryRouter>
  );
};

// A constitution that names no guardrails script removes the one in force.
describe("the create form of a new constitution", () => {
  it("does not continue without a guardrails script", () => {
    const { container } = render(
      <Harness>
        <CreateGovernanceActionForm setStep={() => {}} />
      </Harness>,
    );
    const script = container.querySelector("[name=scriptHash]")!;
    const button = screen.getByTestId("continue-button");
    expect(button).toBeDisabled();

    fireEvent.change(script, { target: { value: "ef".repeat(28) } });
    expect(button).toBeEnabled();

    fireEvent.change(script, { target: { value: "" } });
    expect(button).toBeDisabled();
  });
});
