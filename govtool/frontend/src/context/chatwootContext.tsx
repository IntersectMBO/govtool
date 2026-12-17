import React, {
  useCallback,
  useContext,
  useEffect,
  useMemo,
  useRef,
} from "react";
import { env } from "@/config/env";

type ChatwootSettings = {
  hideMessageBubble?: boolean;
  position?: "left" | "right";
  locale?: string;
  type?: "standard" | "expanded_bubble";
};

type ChatwootAPI = {
  hasLoaded?: boolean;
  toggle: (state?: "open" | "close") => void;
  setUser: (
    identifier: string,
    user: { name?: string; email?: string },
  ) => void;
  setCustomAttributes: (attributes: Record<string, string>) => void;
  reset: () => void;
};

declare global {
  interface Window {
    chatwootSettings?: ChatwootSettings;
    chatwootSDK?: {
      run: (config: { websiteToken: string; baseUrl: string }) => void;
    };
    $chatwoot?: ChatwootAPI;
  }
}

const BASE_URL = env.VITE_CHATWOOT_URL?.replace(/\/+$/, "");
const WEBSITE_TOKEN = env.VITE_CHATWOOT_WEBSITE_TOKEN;
const SCRIPT_ID = "chatwoot-sdk";

const defaultValues = {
  openFeedbackWindow: () => {},
};

export const ChatwootContext = React.createContext(defaultValues);

type ChatwootProviderProps = {
  children?: React.ReactNode;
};

/** Adds the chat's SDK to the page, once. */
const loadSdk = () => {
  if (!BASE_URL || !WEBSITE_TOKEN || document.getElementById(SCRIPT_ID)) return;
  window.chatwootSettings = {
    hideMessageBubble: true,
    position: "right",
    type: "standard",
  };

  const script = document.createElement("script");
  script.id = SCRIPT_ID;
  script.src = `${BASE_URL}/packs/js/sdk.js`;
  script.defer = true;
  script.async = true;
  script.onload = () => {
    window.chatwootSDK?.run({
      websiteToken: WEBSITE_TOKEN,
      baseUrl: BASE_URL,
    });
  };
  script.onerror = (error) => {
    console.error("Failed to load the Chatwoot SDK", error);
    // The next click tries again.
    script.remove();
  };
  document.head.appendChild(script);
};

/**
 * The support chat loads when the user first opens it, so no page sends
 * anything to the chat host before that. Its bubble stays hidden: the
 * Feedback buttons open it.
 */
export const ChatwootProvider = ({ children }: ChatwootProviderProps) => {
  // Set by a click while the chat is still loading; it opens once ready.
  const isOpenRequested = useRef(false);

  useEffect(() => {
    const onReady = () => {
      if (isOpenRequested.current) {
        isOpenRequested.current = false;
        window.$chatwoot?.toggle("open");
      }
    };
    window.addEventListener("chatwoot:ready", onReady);
    return () => {
      window.removeEventListener("chatwoot:ready", onReady);
    };
  }, []);

  const openFeedbackWindow = useCallback(() => {
    if (window.$chatwoot?.hasLoaded) {
      window.$chatwoot.toggle("open");
      return;
    }
    isOpenRequested.current = true;
    // Injecting the SDK twice resets window.$chatwoot after the widget
    // iframe has already completed its handshake, leaving the widget
    // permanently unloaded, so a second click while loading only waits.
    loadSdk();
  }, []);

  const value = useMemo(() => ({ openFeedbackWindow }), [openFeedbackWindow]);

  return (
    <ChatwootContext.Provider value={value}>
      {children}
    </ChatwootContext.Provider>
  );
};

export function useChatwoot() {
  return useContext(ChatwootContext);
}
