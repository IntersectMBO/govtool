import {
  createContext,
  Dispatch,
  ReactNode,
  RefObject,
  SetStateAction,
  useContext,
  useMemo,
  useRef,
  useState,
} from "react";

type Submission = {
  form: number;
  /** The wallet was asked, so leaving the form no longer cancels it. */
  isInWallet: boolean;
};

type GovernanceActionSubmission = {
  /** Names the open create form: another number once it is cleared or closed. */
  formId: RefObject<number>;
  /** What is being submitted, until the wallet answers; null when nothing is. */
  submission: Submission | null;
  setSubmission: Dispatch<SetStateAction<Submission | null>>;
};

const SubmissionContext = createContext<GovernanceActionSubmission>({
  formId: { current: 0 },
  submission: null,
  setSubmission: () => {},
});

/**
 * The create form's submission. It outlives the step that starts it, and the
 * wallet can answer after the user left the page, so it is kept above both.
 */
export const GovernanceActionSubmissionProvider = ({
  children,
}: {
  children: ReactNode;
}) => {
  const formId = useRef(0);
  const [submission, setSubmission] = useState<Submission | null>(null);

  const value = useMemo(
    () => ({ formId, submission, setSubmission }),
    [submission],
  );

  return (
    <SubmissionContext.Provider value={value}>
      {children}
    </SubmissionContext.Provider>
  );
};

export const useGovernanceActionSubmission = () => useContext(SubmissionContext);
