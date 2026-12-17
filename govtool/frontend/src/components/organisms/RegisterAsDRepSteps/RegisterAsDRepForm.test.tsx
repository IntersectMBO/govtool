import { beforeEach, describe, expect, it, vi } from "vitest";
import { fireEvent, render, screen } from "@testing-library/react";

import { RegisterAsDRepForm } from "./RegisterAsDRepForm";

vi.mock("@hooks", () => ({
  useRegisterAsdRepForm: () => ({
    control: {},
    errors: {},
    isError: false,
    register: vi.fn(),
    watch: () => "Ada",
  }),
  useTranslation: () => ({ t: (key: string) => key }),
}));
vi.mock("@molecules", () => ({
  CenteredBoxBottomButtons: ({
    backButtonText,
    onBackButton,
  }: {
    backButtonText: string;
    onBackButton: () => void;
  }) => (
    <button onClick={onBackButton} type="button">
      {backButtonText}
    </button>
  ),
  DRepDataForm: () => null,
}));

describe("RegisterAsDRepForm", () => {
  const setStep = vi.fn();
  beforeEach(() => {
    setStep.mockReset();
  });

  it("goes back to the roles step for a first registration", () => {
    render(<RegisterAsDRepForm setStep={setStep} />);
    fireEvent.click(screen.getByRole("button", { name: "back" }));
    expect(setStep).toHaveBeenCalledWith(1);
  });

  it("goes back to the re-register intro for a returning DRep, rather than leaving", () => {
    render(<RegisterAsDRepForm isReturningDRep setStep={setStep} />);
    fireEvent.click(screen.getByRole("button", { name: "back" }));
    expect(setStep).toHaveBeenCalledWith(0);
  });
});
