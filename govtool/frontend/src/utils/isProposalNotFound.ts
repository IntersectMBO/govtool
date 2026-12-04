import { AxiosError } from "axios";

/**
 * The backend's 404 for an action it does not have live; the detail pages
 * then open the action's outcome. Any other failure is a failed read.
 */
export const isProposalNotFound = (error: unknown): boolean => {
  if (!(error instanceof AxiosError)) return false;
  const message = (error.response?.data as { message?: unknown } | undefined)
    ?.message;
  return (
    typeof message === "string" && /Proposal with id: .* not found/.test(message)
  );
};
