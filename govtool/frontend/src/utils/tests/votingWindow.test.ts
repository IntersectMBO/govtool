import { describe, expect, it } from "vitest";

import { Network } from "@/models";

import { votingWindow } from "../votingWindow";

describe("votingWindow", () => {
  it("closes at the end of the submission epoch plus the lifetime", () => {
    expect(votingWindow(612, 6, Network.mainnet)).toEqual({
      lastEpoch: 618,
      minDays: 30,
    });
  });

  it("counts a preview epoch as one day", () => {
    expect(votingWindow(1385, 30, Network.preview)).toEqual({
      lastEpoch: 1415,
      minDays: 30,
    });
  });

  it("gives no days on a network whose epoch length it does not know", () => {
    expect(votingWindow(10, 6, Network.samchonet)).toEqual({ lastEpoch: 16 });
  });

  it("is unknown without the current epoch or the lifetime", () => {
    expect(votingWindow(undefined, 6, Network.mainnet)).toBeUndefined();
    expect(votingWindow(612, null, Network.mainnet)).toBeUndefined();
  });
});
