import { QueryClient } from "@tanstack/react-query";

import { QUERY_KEYS } from "@/consts";
import { getQueryKey, refetchData } from "./utils";

describe("refetchData", () => {
  it("reads voter info cached under the pending transaction's key and a DRep ID", async () => {
    const client = new QueryClient();
    const transaction = {
      type: "registerAsDrep",
      transactionHash: "ab",
      time: new Date().toISOString(),
    } as const;
    client.setQueryData([QUERY_KEYS.useGetDRepInfoKey, "ab", "aa"], {
      isRegisteredAsDRep: true,
    });

    const result = await refetchData(
      "registerAsDrep",
      client,
      getQueryKey("registerAsDrep", transaction),
      undefined,
    );

    expect(result).toBe(true);
  });

  it("reads the profile again once a metadata update confirms, wherever the wallet is", async () => {
    const client = new QueryClient();
    const invalidate = vi.spyOn(client, "invalidateQueries");

    const result = await refetchData(
      "updateMetaData",
      client,
      getQueryKey("updateMetaData", null),
      undefined,
    );

    // Nothing to wait for: the update has no result to compare.
    expect(result).toBeUndefined();
    expect(invalidate).toHaveBeenCalledWith({ queryKey: [QUERY_KEYS.useGetDRepInfoKey] });
    expect(invalidate).toHaveBeenCalledWith({ queryKey: [QUERY_KEYS.useGetDRepListInfiniteKey] });
  });

  it("reads the delegation cached under the pending transaction's key and a stake key", async () => {
    const client = new QueryClient();
    const transaction = {
      type: "delegate",
      transactionHash: "ab",
      time: new Date().toISOString(),
      resourceId: "cafe",
    } as const;
    client.setQueryData(
      [QUERY_KEYS.getAdaHolderCurrentDelegationKey, "ab", "stake_test1"],
      { dRepHash: "cafe", dRepView: "drep1x", isDRepScriptBased: false, txHash: "ab" },
    );

    const result = await refetchData(
      "delegate",
      client,
      getQueryKey("delegate", transaction),
      "cafe",
    );

    expect(result).toBe("cafe");
  });
});
