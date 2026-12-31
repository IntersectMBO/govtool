import { ReactNode } from "react";
import { render, screen } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { expect, it, vi } from "vitest";

import { ContextProviders } from "./contextProviders";
import { useGovernanceActionSubmission } from "./governanceActionSubmission";

const passThrough = vi.hoisted(() => (name: string, exports = {}) => () => ({
  [name]: ({ children }: { children: ReactNode }) => children,
  ...exports,
}));

vi.mock("./appContext", passThrough("AppContextProvider"));
vi.mock("./wallet", passThrough("CardanoProvider", { useCardano: () => ({}) }));
vi.mock("./modal", passThrough("ModalProvider", { useModal: () => ({}) }));
vi.mock("./snackbar", passThrough("SnackbarProvider", { useSnackbar: () => ({}) }));
vi.mock("./dataActionsBar", passThrough("DataActionsBarProvider"));
vi.mock("./pagination", passThrough("PaginationProvider"));
vi.mock("./featureFlag", passThrough("FeatureFlagProvider"));
vi.mock("./governanceAction", passThrough("GovernanceActionProvider"));
vi.mock("./adaHandle", passThrough("AdaHandleProvider"));
vi.mock("./proposalDiscussion", passThrough("ProposalDiscussionProvider"));

const Submit = () => {
  const { submission, setSubmission } = useGovernanceActionSubmission();
  return (
    <button onClick={() => setSubmission({ form: 1, isInWallet: true })} type="button">
      {submission ? "Submitting" : "Submit"}
    </button>
  );
};

// Without its provider the create form works, but could submit an action twice.
it("keeps the create form's submission for the whole app", async () => {
  render(<ContextProviders><Submit /></ContextProviders>);
  await userEvent.click(screen.getByText("Submit"));

  expect(screen.getByText("Submitting")).toBeInTheDocument();
});
