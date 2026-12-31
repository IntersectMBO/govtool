import { ReactNode } from "react";
import { fireEvent, render, screen, waitFor } from "@testing-library/react";
import { FormProvider, useForm, useFormContext } from "react-hook-form";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { GovernanceActionType } from "@/types/governanceAction";
import { encodeCIP129Identifier } from "@/utils/cip129identifier";

import { CreateGovernanceActionForm } from "./CreateGovernanceActionForm";

const at = (epoch: number) => ({
  epoch_no: epoch,
  gov_action_lifetime: 6,
  committee_max_term_length: 146,
});
const app = vi.hoisted(() => ({
  epochParams: undefined as unknown,
  refreshEpochParams: vi.fn(async () => undefined),
}));
beforeEach(() => {
  app.epochParams = at(600);
  app.refreshEpochParams.mockClear();
});

vi.mock("@/hooks/forms/useCreateGovernanceActionForm", () => ({
  useCreateGovernanceActionForm: () => {
    const { control, formState, getValues, register, reset, trigger, watch } =
      useFormContext();
    return {
      control,
      epochParams: app.epochParams,
      errors: formState.errors,
      getValues,
      refreshEpochParams: app.refreshEpochParams,
      register,
      reset,
      trigger,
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

  // New parameters refill a parameter change's field, over what was typed.
  it("leaves the epoch parameters alone for another action", () => {
    render(
      <Harness type={GovernanceActionType.ParameterChange}>
        <CreateGovernanceActionForm setStep={() => {}} />
      </Harness>,
    );
    expect(app.refreshEpochParams).not.toHaveBeenCalled();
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

  const form = () => (
    <Harness type={GovernanceActionType.NewCommittee}>
      <CreateGovernanceActionForm setStep={() => {}} />
    </Harness>
  );
  const renderCommitteeChange = () => {
    const { rerender } = render(form());
    ["title", "abstract", "motivation", "rationale"].forEach((name) =>
      type(`${name}-input`, "Text"),
    );
    type(field.numerator, "2");
    type(field.denominator, "3");
    return (epochParams: unknown) => {
      app.epochParams = epochParams;
      rerender(form());
    };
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

  it.each([
    ["the epoch changes while the form is open", at(600)],
    ["the current epoch was not known yet", undefined],
  ])("checks an entered epoch again when %s", async (_, before) => {
    app.epochParams = before;
    const setEpochParams = renderCommitteeChange();
    type(field.add, member("a1"));
    type(field.epoch, "601");
    await canContinue(true);

    setEpochParams(at(601));
    expect(await screen.findByText(/after the current one, 601/)).toBeInTheDocument();
    await canContinue(false);
    type(field.epoch, "602");
    await canContinue(true);
  });

  it("shows no error under a field not reached yet when the epoch changes", async () => {
    const { rerender } = render(form());
    type(field.epoch, "601");
    app.epochParams = at(601);
    rerender(form());

    expect(await screen.findByText(/after the current one, 601/)).toBeInTheDocument();
    expect(screen.queryByText("This field is required")).toBeNull();
  });

  it("reads the current epoch as it opens", () => {
    renderCommitteeChange();
    expect(app.refreshEpochParams).toHaveBeenCalledTimes(1);
  });

  it("says which kind of ID it takes when given an older one", async () => {
    renderCommitteeChange();
    const older = encodeCIP129Identifier({ txID: "a1".repeat(28), bech32Prefix: "cc_cold" });
    expect(older).toMatch(/^cc_cold1/);
    type(field.add, older);

    expect(
      await screen.findByText(/CIP-129.*61 characters, starting with cc_cold1z/),
    ).toBeInTheDocument();
    // What it says holds for a key and a script, whatever the hash.
    ["1200", "12ff", "1300", "13ff"].forEach((start) => {
      const id = encodeCIP129Identifier({
        txID: start.padEnd(58, "a"),
        bech32Prefix: "cc_cold",
      });
      expect(id).toMatch(/^cc_cold1z/);
      expect(id).toHaveLength(61);
    });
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
