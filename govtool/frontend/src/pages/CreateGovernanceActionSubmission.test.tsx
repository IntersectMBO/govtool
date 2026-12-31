import { useMemo, useState } from "react";
import { act, fireEvent, render, screen, waitFor, within } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { ThemeProvider } from "@mui/material/styles";
import { BrowserRouter, Link, Route, Routes } from "react-router";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";
import { Modal } from "@atoms";
import * as context from "@context";
import { LoadingModal, StatusModal } from "@organisms";
import { GovernanceActionSubmissionProvider } from "@/context/governanceActionSubmission";
import { theme } from "@/theme";

import { CreateGovernanceAction } from "./CreateGovernanceAction";

const mocks = vi.hoisted(() => ({
  app: {
    cExplorerBaseUrl: "https://cexplorer.io",
    ensureEpochParams: async () => undefined,
    epochParams: { epoch_no: 600, gov_action_deposit: 1, gov_action_lifetime: 6 },
    network: "preview",
  },
  buildInfo: vi.fn<(details: { hash: string; url: string }) => Promise<object>>(),
  submit: vi.fn(),
  validate: vi.fn(),
}));

vi.mock("@/context/appContext", () => ({ useAppContext: () => mocks.app }));
// The dialog store is context/modal's, which cannot load here: it imports the
// dialogs, and they import this module.
vi.mock("@context", async () => {
  const { createContext, useContext } = await import("react");
  const ModalContext = createContext({});
  return {
    ModalContext,
    useAppContext: () => mocks.app,
    useCardano: () => ({
      buildNewInfoGovernanceAction: mocks.buildInfo,
      buildSignSubmitConwayCertTx: mocks.submit,
    }),
    useChatwoot: () => ({}),
    useFeatureFlag: () => ({ isCip179Enabled: false }),
    useModal: () => useContext(ModalContext),
    useSnackbar: () => ({ addErrorAlert: () => {} }),
  };
});
vi.mock("@/hooks/mutations", () => ({
  useValidateMutation: () => ({ validateMetadata: mocks.validate }),
}));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  checkIsWalletConnected: () => true,
  // Its hash follows what was typed, as the real file's does.
  generateJsonld: async (body: unknown) => ({ body }),
}));
vi.mock("@molecules", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@molecules")>()),
  CenteredBoxPageWrapper: ({
    children,
    onClickBackToDashboard,
  }: {
    children: React.ReactNode;
    onClickBackToDashboard: (to?: string) => void;
  }) => (
    <>
      <button onClick={() => onClickBackToDashboard("/dreps")} type="button">DReps</button>
      {children}
    </>
  ),
}));

const { ModalContext } = context as unknown as { ModalContext: React.Context<object> };
const NO_DIALOG = { state: null, type: "none" };

// The open dialog, as App.tsx draws it.
const Dialogs = ({ children }: { children: React.ReactNode }) => {
  const [modal, openModal] = useState(NO_DIALOG);
  const value = useMemo(
    () => ({ closeModal: () => openModal(NO_DIALOG), openModal, state: modal.state }),
    [modal],
  );
  return (
    <ModalContext.Provider value={value}>
      {children}
      {modal.type !== "none" && (
        <Modal handleClose={value.closeModal} open>
          {modal.type === "loadingModal" ? <LoadingModal /> : <StatusModal />}
        </Modal>
      )}
    </ModalContext.Provider>
  );
};

const user = userEvent.setup({ delay: null, pointerEventsCheck: 0 });
const type = (testId: string, value: string) =>
  fireEvent.change(screen.getByTestId(testId), { target: { value } });
const click = (testId: string) => user.click(screen.getByTestId(testId));
const next = () => click("continue-button");
const submitButton = () => screen.getByTestId("continue-button");
const title = () => screen.getByTestId("title-input");

const renderApp = () => {
  window.history.replaceState(null, "", "/actions/new");
  render(
    <ThemeProvider theme={theme}>
      <BrowserRouter>
        <Dialogs>
          <GovernanceActionSubmissionProvider>
            <Routes>
              <Route element={<CreateGovernanceAction />} path="/actions/new" />
              <Route element="The dashboard" path="/dashboard" />
              <Route element={<Link to="/actions/new">Propose</Link>} path="/dreps" />
            </Routes>
          </GovernanceActionSubmissionProvider>
        </Dialogs>
      </BrowserRouter>
    </ThemeProvider>,
  );
};

// From the type step, whose choice opens an empty form.
const startForm = async (name: string) => {
  await click("InfoAction-radio");
  await next();
  type("title-input", name);
};
const goToSubmit = async () => {
  await next();
  await next();
  const checkbox = within(screen.getByTestId("create-ga-store-data")).getByRole("checkbox");
  if (!(checkbox as HTMLInputElement).checked) await user.click(checkbox);
  await next();
};
const fillToSubmit = async (name: string) => {
  await startForm(name);
  type("abstract-input", "a");
  type("motivation-input", "m");
  type("rationale-input", "r");
  await goToSubmit();
  type("metadata-url-input", "https://x.io/a.jsonld");
};

// The wallet's answers, in the order it was asked.
let answers: { decline: () => void; fail: () => void; sign: () => void }[] = [];
const answer = async (request: number, how: "decline" | "sign") => {
  await act(async () => answers[request][how]());
};
// The wallet is asked, and the user puts the "checking" dialog away meanwhile.
const submitAndCloseDialog = async () => {
  const asked = mocks.submit.mock.calls.length;
  await waitFor(() => expect(submitButton()).toBeEnabled());
  await next();
  await waitFor(() => expect(mocks.submit).toHaveBeenCalledTimes(asked + 1));
  await closeDialog();
};
const closeDialog = async () => {
  await user.click(document.querySelector(".MuiBackdrop-root") as Element);
  await waitFor(() => expect(document.querySelector(".MuiModal-root")).toBeNull());
};
const leaveToDReps = async () => {
  await user.click(screen.getByText("DReps"));
  await click("confirm-modal-button");
  await screen.findByText("Propose");
};
const openAnotherForm = async (name: string) => {
  await user.click(screen.getByText("Propose"));
  await next();
  await startForm(name);
};
const lastBuilt = () => mocks.buildInfo.mock.lastCall?.[0];

describe("submitting a governance action", () => {
  beforeEach(async () => {
    answers = [];
    mocks.buildInfo.mockReset().mockResolvedValue({});
    mocks.submit.mockReset().mockImplementation(
      () =>
        new Promise((resolve, reject) => {
          answers.push({
            decline: () => reject(new Error("user declined")),
            fail: () => reject(new Error("rejected by node")),
            sign: () => resolve("tx"),
          });
        }),
    );
    mocks.validate.mockReset().mockResolvedValue({ valid: true });
    renderApp();
    await next();
  });

  describe("while the wallet waits", () => {
    it("does not ask it again from the last step, reached again through Edit", async () => {
      await fillToSubmit("First");
      await submitAndCloseDialog();
      await click("back-button");
      await goToSubmit();

      expect(submitButton()).toBeDisabled();
      await answer(0, "decline");
      await closeDialog();
      expect(submitButton()).toBeEnabled();
      expect(mocks.submit).toHaveBeenCalledTimes(1);
    });

    it.each([
      ["from the same page", async () => {
        await click("back-button");
        await click("back-button");
      }],
      ["from the page opened again", async () => {
        await leaveToDReps();
        await user.click(screen.getByText("Propose"));
        await next();
      }],
    ])("does not ask it for another action %s", async (_, startAgain) => {
      await fillToSubmit("First");
      await submitAndCloseDialog();
      await startAgain();
      await fillToSubmit("Second");

      expect(submitButton()).toBeDisabled();
      expect(screen.getByText(/reload this page/)).toBeInTheDocument();
      await answer(0, "sign");
      await closeDialog();
      expect(submitButton()).toBeEnabled();
      expect(screen.queryByText(/reload this page/)).not.toBeInTheDocument();
      expect(mocks.submit).toHaveBeenCalledTimes(1);
    });

    it("says on leaving that the wallet can still submit it", async () => {
      const leaving = () => screen.getByTestId("cancel-governance-action-creation-modal");
      await fillToSubmit("First");
      await user.click(screen.getByText("DReps"));
      expect(leaving()).not.toHaveTextContent(/decline it there/);
      await closeDialog();
      await submitAndCloseDialog();
      await user.click(screen.getByText("DReps"));

      expect(leaving()).toHaveTextContent(/decline it there/);
      // Another form's request goes on whether or not the user leaves this one.
      await click("confirm-modal-button");
      await openAnotherForm("Second");
      await user.click(screen.getByText("DReps"));
      expect(leaving()).not.toHaveTextContent(/decline it there/);
    });
  });

  it("leaves the form from whichever step the user is on once the action is submitted", async () => {
    await fillToSubmit("First");
    await submitAndCloseDialog();
    await click("back-button");
    await answer(0, "sign");

    expect(screen.getByText("The dashboard")).toBeInTheDocument();
    expect(screen.getByTestId("confirm-modal-button")).toHaveTextContent("Back to Dashboard");
  });

  it("leaves a user who went elsewhere there, with a dialog that only closes", async () => {
    await fillToSubmit("First");
    await submitAndCloseDialog();
    await leaveToDReps();
    await answer(0, "sign");

    expect(screen.getByTestId("governance-action-submitted-modal")).toBeInTheDocument();
    await click("confirm-modal-button");
    expect(window.location.pathname).toBe("/dreps");
  });

  it("says why an action signed after its form was left failed", async () => {
    await fillToSubmit("First");
    await submitAndCloseDialog();
    await leaveToDReps();
    await act(async () => answers[0].fail());

    expect(screen.getByTestId("create-governance-action-error-modal")).toHaveTextContent(/Submission failed.*Details: rejected by node/);
  });

  describe("keeps the new form open when an earlier one's wallet request", () => {
    const newForm: [string, () => Promise<void>][] = [
      ["on the page opened again", async () => {
        await leaveToDReps();
        await openAnotherForm("Second");
      }],
      ["started from the type step", async () => {
        await click("back-button");
        await click("back-button");
        await startForm("Second");
      }],
    ];

    it.each(newForm)("is signed: %s", async (_, startAnother) => {
      await fillToSubmit("First");
      await submitAndCloseDialog();
      await startAnother();
      await answer(0, "sign");

      expect(screen.getByTestId("governance-action-submitted-modal")).toBeInTheDocument();
      expect(title()).toHaveValue("Second");
      // Nor does the dialog's button lead away from it.
      expect(screen.getByTestId("confirm-modal-button")).toHaveTextContent("Close");
      await click("confirm-modal-button");
      expect(title()).toHaveValue("Second");
      expect(window.location.pathname).toBe("/actions/new");
    });

    it.each(newForm)("is declined: %s", async (_, startAnother) => {
      await fillToSubmit("First");
      await submitAndCloseDialog();
      await startAnother();
      await answer(0, "decline");

      // Its details are gone, so there is nothing to edit or to try again.
      expect(screen.getByTestId("create-governance-action-error-modal")).not.toHaveTextContent(/still on this page/);
      expect(screen.queryByTestId("cancel-modal-button")).not.toBeInTheDocument();
      expect(screen.getByTestId("confirm-modal-button")).toHaveTextContent("Close");
      await click("confirm-modal-button");
      expect(title()).toHaveValue("Second");
      expect(mocks.submit).toHaveBeenCalledTimes(1);
    });
  });

  it("does not ask the wallet for an action cancelled during the checks, nor hold up another", async () => {
    let finishCheck = () => {};
    mocks.validate.mockImplementationOnce(
      () => new Promise((resolve) => { finishCheck = () => resolve({ valid: true }); }),
    );
    await fillToSubmit("First");
    await waitFor(() => expect(submitButton()).toBeEnabled());
    await next();
    await waitFor(() => expect(mocks.validate).toHaveBeenCalled());
    await closeDialog();
    // The wallet has nothing to answer yet.
    expect(submitButton()).toBeDisabled();
    expect(screen.queryByText(/reload this page/)).not.toBeInTheDocument();
    await leaveToDReps();
    await user.click(screen.getByText("Propose"));
    await next();
    await fillToSubmit("Second");
    await submitAndCloseDialog();
    await act(async () => finishCheck());

    expect(await screen.findByTestId("create-governance-action-error-modal")).toHaveTextContent(/was not submitted/);
    await closeDialog();
    // The end of the first one's checks is not the end of the second's request.
    expect(submitButton()).toBeDisabled();
    expect(mocks.submit).toHaveBeenCalledTimes(1);
  });

  it("does not try again for a form left with the browser's Back", async () => {
    await fillToSubmit("First");
    await submitAndCloseDialog();
    await answer(0, "decline");
    await act(async () => {
      window.history.pushState(null, "", "/dreps");
      window.dispatchEvent(new PopStateEvent("popstate"));
    });
    expect(screen.getByText("Propose")).toBeInTheDocument();
    await user.click(screen.getByText("Try again"));

    expect(screen.getByTestId("create-governance-action-error-modal")).toHaveTextContent(/whose form you left was not submitted/);
    await click("confirm-modal-button");
    expect(mocks.submit).toHaveBeenCalledTimes(1);
  });

  it.each([
    ["on the details step", false],
    ["on the last step again", true],
  ])("does not try again with details that were edited since, %s", async (_, isBack) => {
    await fillToSubmit("First");
    await submitAndCloseDialog();
    const first = lastBuilt();
    await click("back-button");
    type("title-input", "Edited");
    if (isBack) await goToSubmit();
    await answer(0, "decline");

    // Only the way through the checks and the review submits an edited action.
    expect(screen.queryByText("Try again")).not.toBeInTheDocument();
    await click("confirm-modal-button");
    if (!isBack) await goToSubmit();
    await submitAndCloseDialog();
    expect(mocks.submit).toHaveBeenCalledTimes(2);
    expect(lastBuilt()?.hash).not.toBe(first?.hash);
  });
});
