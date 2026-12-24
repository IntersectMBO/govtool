import { ReactNode } from "react";
import { fireEvent, render, screen, waitFor } from "@testing-library/react";
import { FormProvider, useForm, useFormContext } from "react-hook-form";
import { describe, expect, it, vi } from "vitest";

import { GovernanceActionType } from "@/types/governanceAction";
import { encodeCIP129Identifier } from "@/utils/cip129identifier";

import { CreateGovernanceActionForm } from "./CreateGovernanceActionForm";

vi.mock("@/hooks/forms/useCreateGovernanceActionForm", () => ({
  useCreateGovernanceActionForm: () => {
    const { control, formState, getValues, register, reset, watch } = useFormContext();
    return {
      control,
      epochParams: { epoch_no: 600, gov_action_lifetime: 6, committee_max_term_length: 146 },
      errors: formState.errors,
      getValues,
      register,
      reset,
      watch,
    };
  },
}));

vi.mock("@/context/featureFlag", () => ({
  useFeatureFlag: () => ({ isCip179Enabled: false }),
}));

vi.mock("@/components/molecules/CenteredBoxBottomButtons", () => ({
  CenteredBoxBottomButtons: ({ disableActionButton }: { disableActionButton: boolean }) => (
    <button disabled={disableActionButton} type="button">Continue</button>
  ),
}));

const Harness = ({ children, type }: { children: ReactNode; type: GovernanceActionType }) => {
  const methods = useForm({
    mode: "onChange",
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

describe("the Committee Change form", () => {
  const member = (hash: string) =>
    encodeCIP129Identifier({ txID: `12${hash.repeat(28)}`, bech32Prefix: "cc_cold" });
  const field = {
    numerator: "numerator-input",
    denominator: "denominator-input",
    add: "new-committee-member-input",
    epoch: "expiry-epoch-input",
    remove: "remove-committee-member-input",
  };
  const type = (id: string, value: string) =>
    fireEvent.change(screen.getByTestId(id), { target: { value } });
  const canContinue = (expected: boolean) =>
    waitFor(() =>
      expect(screen.getByText("Continue")).toHaveProperty("disabled", !expected),
    );

  const renderCommitteeChange = () => {
    render(
      <Harness type={GovernanceActionType.NewCommittee}>
        <CreateGovernanceActionForm setStep={() => {}} />
      </Harness>,
    );
    ["title", "abstract", "motivation", "rationale"].forEach((name) =>
      type(`${name}-input`, "Text"),
    );
    type(field.numerator, "2");
    type(field.denominator, "3");
  };

  it("needs only the quorum, and says which fields are optional", async () => {
    renderCommitteeChange();

    await canContinue(true);
    expect(screen.getAllByText(/^Optional\./)).toHaveLength(3);
    type(field.numerator, "");
    await canContinue(false);
  });

  it("takes a member to add or one to remove on its own", async () => {
    renderCommitteeChange();
    type(field.add, member("a1"));
    type(field.epoch, "700");
    await canContinue(true);

    type(field.add, "");
    type(field.epoch, "");
    type(field.remove, member("b1"));
    await canContinue(true);
  });

  it("asks for the epoch as soon as a member is entered, and stops asking once it is removed", async () => {
    renderCommitteeChange();
    type(field.add, member("a1"));

    expect(await screen.findByText(/Enter the epoch this member's term ends/)).toBeInTheDocument();
    await canContinue(false);
    type(field.add, "");
    await canContinue(true);
    expect(screen.queryByText(/Enter the epoch this member's term ends/)).toBeNull();
  });

  it("refuses an epoch that has started, which the ledger would", async () => {
    renderCommitteeChange();
    type(field.add, member("a1"));
    type(field.epoch, "600");

    expect(await screen.findByText(/after the current one, 600/)).toBeInTheDocument();
    await canContinue(false);
    type(field.epoch, "601");
    await canContinue(true);
  });

  it("refuses an epoch no approval could reach, whenever it came", async () => {
    renderCommitteeChange();
    type(field.add, member("a1"));
    // The action can be approved up to epoch 607, for a term of 146 epochs.
    type(field.epoch, "754");

    expect(await screen.findByText(/Enter epoch 753 or an earlier one/)).toBeInTheDocument();
    await canContinue(false);
    type(field.epoch, "753");
    await canContinue(true);
  });

  it("asks for the member when only an epoch is entered", async () => {
    renderCommitteeChange();
    type(field.epoch, "700");

    expect(await screen.findByText(/Enter the member this expiry epoch is for/)).toBeInTheDocument();
    await canContinue(false);
  });

  it("shows no error under a quorum field not reached yet", async () => {
    render(
      <Harness type={GovernanceActionType.NewCommittee}>
        <CreateGovernanceActionForm setStep={() => {}} />
      </Harness>,
    );
    type(field.numerator, "x");
    expect(await screen.findByText(/Enter a whole number/)).toBeInTheDocument();
    type(field.numerator, "2");
    await waitFor(() => expect(screen.queryByText(/Enter a whole number/)).toBeNull());
    expect(screen.queryByText("This field is required")).toBeNull();
  });

  it("clears an error its other field settles", async () => {
    renderCommitteeChange();
    type(field.denominator, "1");
    expect(await screen.findByText(/no higher than the denominator/)).toBeInTheDocument();
    type(field.denominator, "3");
    await canContinue(true);
    type(field.numerator, "4");
    expect(await screen.findByText(/no higher than the denominator/)).toBeInTheDocument();
    type(field.numerator, "1");
    await canContinue(true);

    type(field.remove, member("a1"));
    type(field.add, member("a1"));
    type(field.epoch, "700");
    expect(await screen.findByText(/being added/)).toBeInTheDocument();
    type(field.add, member("c1"));
    await canContinue(true);
  });
});
