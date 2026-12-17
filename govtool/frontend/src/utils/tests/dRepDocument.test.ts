import { MetadataValidationStatus } from "@models";

import { trustedDRepText } from "../dRepDocument";

const dRep = {
  givenName: "Sarah Jenkins",
  objectives: "Scaling",
  motivations: "Community",
  qualifications: null,
};

describe("trustedDRepText", () => {
  it("is the document's name and first filled field once it passed or while it is checked", () => {
    expect(trustedDRepText(dRep, undefined)).toEqual({ givenName: "Sarah Jenkins", summary: "Scaling" });
    expect(trustedDRepText({ ...dRep, objectives: "" }, undefined).summary).toBe("Community");
  });

  it("is nothing from a document that failed its check", () => {
    expect(trustedDRepText(dRep, MetadataValidationStatus.INVALID_HASH)).toEqual({
      givenName: undefined,
      summary: undefined,
    });
  });
});
