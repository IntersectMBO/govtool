import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import { MUTATION_KEYS } from "@consts";
import { MetadataValidationStatus } from "@models";

import { useDRepMetadataStatus } from "./useDRepMetadataStatus";

const mocks = vi.hoisted(() => ({ postValidate: vi.fn() }));
vi.mock("@services", () => ({ postValidate: mocks.postValidate }));

const url = "https://example.org/drep.jsonld";
const hash = "ab".repeat(32);

// The app's defaults (main.tsx): a mounted query does not refetch on its own.
// No retries, so a failed request settles at once.
const appClient = () =>
  new QueryClient({
    defaultOptions: {
      queries: { refetchOnMount: false, refetchOnWindowFocus: false, retry: false },
    },
  });

const render = (client = appClient(), document: string | null = url) => {
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(() => useDRepMetadataStatus(document, document && hash), { wrapper });
};

beforeEach(() => vi.clearAllMocks());

describe("useDRepMetadataStatus", () => {
  it("reuses the check a directory card already made, with no request", () => {
    const client = appClient();
    // validateMetadata's key: hash, url, then whether the url was refetched.
    client.setQueryData([MUTATION_KEYS.postValidateKey, hash, url, false], {
      valid: false,
      status: MetadataValidationStatus.INVALID_HASH,
    });
    const hook = render(client);
    expect(hook.result.current.status).toBe(MetadataValidationStatus.INVALID_HASH);
    expect(mocks.postValidate).not.toHaveBeenCalled();
  });

  it("checks the document as CIP-119 and has no status once it passed", async () => {
    mocks.postValidate.mockResolvedValue({ valid: true, metadata: {} });
    const hook = render();
    expect(hook.result.current.isValidating).toBe(true);
    await waitFor(() => expect(hook.result.current.isValidating).toBe(false));
    expect(hook.result.current.status).toBeUndefined();
    expect(mocks.postValidate).toHaveBeenCalledWith({ standard: "CIP119", url, hash });
  });

  it("treats a failed request as a failed check", async () => {
    mocks.postValidate.mockRejectedValue(new Error("timeout"));
    const hook = render();
    await waitFor(() =>
      expect(hook.result.current.status).toBe(MetadataValidationStatus.INTERNAL_ERROR));
  });

  it("checks again on a later view after a failed request, rather than keep the failure", async () => {
    // One network blip must not hide the DRep's name for the whole session.
    const client = appClient();
    mocks.postValidate.mockRejectedValueOnce(new Error("timeout"));
    const first = render(client);
    await waitFor(() =>
      expect(first.result.current.status).toBe(MetadataValidationStatus.INTERNAL_ERROR));
    first.unmount();

    mocks.postValidate.mockResolvedValue({ valid: true, metadata: {} });
    const second = render(client);
    await waitFor(() => expect(second.result.current.isValidating).toBe(false));
    expect(second.result.current.status).toBeUndefined();
    expect(mocks.postValidate).toHaveBeenCalledTimes(2);
  });

  it("checks nothing for a DRep without a document", () => {
    const hook = render(appClient(), null);
    expect(hook.result.current).toEqual({ status: undefined, isValidating: false });
    expect(mocks.postValidate).not.toHaveBeenCalled();
  });
});
