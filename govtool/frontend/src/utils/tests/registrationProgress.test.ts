import { describe, expect, it } from "vitest";

import { registrationProgress, TAKING_LONGER_AFTER_MS } from "../registrationProgress";

describe("registrationProgress", () => {
  it("waits while the registration is pending", () => {
    expect(registrationProgress({ isPending: true, isRegistered: false, waitedMs: 5_000 })).toBe(
      "waiting",
    );
  });

  it("says it is taking longer after a minute of waiting", () => {
    expect(
      registrationProgress({
        isPending: true,
        isRegistered: false,
        waitedMs: TAKING_LONGER_AFTER_MS + 1,
      }),
    ).toBe("takingLonger");
  });

  it("is confirmed once the voter info shows the DRep, pending or not", () => {
    expect(registrationProgress({ isPending: true, isRegistered: true, waitedMs: 0 })).toBe(
      "confirmed",
    );
    expect(registrationProgress({ isPending: false, isRegistered: true, waitedMs: 0 })).toBe(
      "confirmed",
    );
  });

  it("is not confirmed when the app stopped waiting and no registration shows", () => {
    expect(registrationProgress({ isPending: false, isRegistered: false, waitedMs: 200_000 })).toBe(
      "notConfirmed",
    );
  });
});
