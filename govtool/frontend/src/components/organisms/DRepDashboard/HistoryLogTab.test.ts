import { describe, expect, it } from "vitest";

import { fallbackHistory } from "./HistoryLogTab";

type Data = Parameters<typeof fallbackHistory>[0];

const data = (dRep: Record<string, unknown>) =>
  ({
    dRep: { status: "Active", metadataHash: "", ...dRep },
    voter: { dRepRegisterTxHash: "newest-certificate-tx", url: null },
    registeredEpoch: 600,
  }) as unknown as Data;

describe("fallbackHistory", () => {
  it("dates the Registered row by the registration certificate, not the latest update", () => {
    const [row] = fallbackHistory(
      data({
        registrationDate: "2026-01-01T00:00:00Z",
        registrationTxHash: "registration-tx",
        latestRegistrationDate: "2026-06-01T00:00:00Z",
      }),
    );
    expect(row.at.time).toBe("2026-01-01T00:00:00Z");
    expect(row.txHash).toBe("registration-tx");
  });

  it("shows no row from a backend that sends no registration fields", () => {
    // Its newest certificate may be an update, so neither its date nor its
    // transaction is the registration's.
    expect(
      fallbackHistory({
        ...data({ latestRegistrationDate: "2026-06-01T00:00:00Z" }),
        registeredEpoch: undefined,
      } as Data),
    ).toEqual([]);
  });

  it("treats an empty registration hash as missing", () => {
    // The fixture provider has no hashes and sends "".
    const [row] = fallbackHistory(
      data({ registrationDate: "2026-01-01T00:00:00Z", registrationTxHash: "" }),
    );
    expect(row.txHash).toBe("newest-certificate-tx");
  });

  it("keeps a registration the provider cannot date, by its epoch", () => {
    const [row] = fallbackHistory(data({ registrationDate: null, latestRegistrationDate: "2026-06-01T00:00:00Z" }));
    expect(row.at).toEqual({ epoch: 600, time: null });
  });

  it("shows no row when neither the date nor the epoch is known", () => {
    expect(
      fallbackHistory({ ...data({ registrationDate: null }), registeredEpoch: undefined } as Data),
    ).toEqual([]);
  });
});
