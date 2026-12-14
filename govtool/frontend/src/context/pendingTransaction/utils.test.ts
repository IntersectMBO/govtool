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

  it("drops the pre-update profile a closed page cached, so it reads afresh when it opens", async () => {
    // main.tsx turns refetchOnMount off, so an entry nothing observes at
    // confirmation would otherwise come back unchanged.
    const client = new QueryClient();
    const list = [QUERY_KEYS.useGetDRepListInfiniteKey, "noPendingTransaction", "", "drep1", "", ""];
    const history = [QUERY_KEYS.drepDashboardHistoryKey, undefined, "drep1", 1, 10, "desc"];
    const voter = [QUERY_KEYS.useGetDRepInfoKey, undefined, "drep1"];
    client.setQueryData(list, { pages: [{ elements: [{ givenName: "Old" }] }] });
    client.setQueryData(history, { elements: [] });
    client.setQueryData(voter, { url: "https://old" });

    await refetchData("updateMetaData", client, getQueryKey("updateMetaData", null), undefined);

    expect(client.getQueryData(list)).toBeUndefined();
    expect(client.getQueryData(history)).toBeUndefined();
    expect(client.getQueryData(voter)).toBeUndefined();
  });

  it("drops the pre-vote vote list a closed page cached once the vote confirms", async () => {
    const client = new QueryClient();
    const before = [QUERY_KEYS.useGetDRepVotesByIdKey, undefined, "drep1"];
    client.setQueryData(before, []);
    const transaction = {
      type: "vote",
      transactionHash: "ab",
      time: new Date().toISOString(),
      resourceId: "cd#0",
    } as const;

    await refetchData("vote", client, getQueryKey("vote", transaction), undefined);

    expect(client.getQueryData(before)).toBeUndefined();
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
