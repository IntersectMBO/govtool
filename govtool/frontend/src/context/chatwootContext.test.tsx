import { act, fireEvent, render, screen } from "@testing-library/react";
import { afterEach, describe, expect, it, vi } from "vitest";

import { ChatwootProvider, useChatwoot } from "./chatwootContext";

vi.mock("@/config/env", () => ({
  env: { VITE_CHATWOOT_URL: "https://chat.example/", VITE_CHATWOOT_WEBSITE_TOKEN: "token" },
}));

const sdk = () => document.getElementById("chatwoot-sdk") as HTMLScriptElement | null;

const Feedback = () => {
  const { openFeedbackWindow } = useChatwoot();
  return (
    <button onClick={openFeedbackWindow} type="button">
      Feedback
    </button>
  );
};

const renderProvider = () =>
  render(
    <ChatwootProvider>
      <Feedback />
    </ChatwootProvider>,
  );

describe("ChatwootProvider", () => {
  afterEach(() => {
    sdk()?.remove();
    delete window.$chatwoot;
    delete window.chatwootSettings;
  });

  it("loads nothing from the chat host until the user opens the chat", () => {
    renderProvider();
    expect(sdk()).toBeNull();
  });

  it("loads the chat on the first click and opens it once it is ready", () => {
    renderProvider();
    fireEvent.click(screen.getByText("Feedback"));
    expect(sdk()?.src).toBe("https://chat.example/packs/js/sdk.js");

    const toggle = vi.fn();
    window.$chatwoot = { hasLoaded: true, toggle } as unknown as typeof window.$chatwoot;
    act(() => {
      window.dispatchEvent(new Event("chatwoot:ready"));
    });
    expect(toggle).toHaveBeenCalledWith("open");
  });

  it("opens a loaded chat straight away, without loading it again", () => {
    renderProvider();
    fireEvent.click(screen.getByText("Feedback"));
    const toggle = vi.fn();
    window.$chatwoot = { hasLoaded: true, toggle } as unknown as typeof window.$chatwoot;
    act(() => {
      window.dispatchEvent(new Event("chatwoot:ready"));
    });
    toggle.mockClear();

    fireEvent.click(screen.getByText("Feedback"));
    expect(toggle).toHaveBeenCalledWith("open");
    expect(document.querySelectorAll("#chatwoot-sdk")).toHaveLength(1);
  });
});
