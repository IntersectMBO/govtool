import type { SnackbarOrigin } from "@mui/material/Snackbar";
import {
  createContext,
  useCallback,
  useContext,
  useEffect,
  useMemo,
  useState,
} from "react";
import { Box, IconButton, Slide, SlideProps, Snackbar } from "@mui/material";
import { CircleCheck, CircleX, TriangleAlert, X } from "lucide-react";

import { SnackbarSeverity } from "@models";
import { useTranslation } from "@hooks";
import { ds, RADIUS } from "@/consts/designTokens";

interface ProviderProps {
  children: React.ReactNode;
}

interface SnackbarContextType {
  addSuccessAlert: (message: string, autoHideDuration?: number) => void;
  addErrorAlert: (message: string, autoHideDuration?: number) => void;
  addWarningAlert: (message: string, autoHideDuration?: number) => void;
  addChangesSavedAlert: () => void;
}

interface SnackbarMessage {
  key: number;
  message: string;
  severity: SnackbarSeverity;
  autoHideDuration: number;
}

interface State {
  open: boolean;
  messageInfo?: SnackbarMessage;
}

const SnackbarContext = createContext<SnackbarContextType>(
  {} as SnackbarContextType,
);
SnackbarContext.displayName = "SnackbarContext";

const DEFAULT_AUTO_HIDE_DURATION = 2000;
const defaultState: State = {
  open: false,
  messageInfo: undefined,
};
const defaultPosition = {
  vertical: "top",
  horizontal: "center",
} as SnackbarOrigin;

// Filled tones whose white text reaches 4.5:1: the old #62BC52 green did not.
const TONES: Record<SnackbarSeverity, { bg: string; Icon: typeof CircleCheck }> = {
  success: { bg: ds.success["700"], Icon: CircleCheck },
  warning: { bg: ds.warning["700"], Icon: TriangleAlert },
  error: { bg: ds.error["600"], Icon: CircleX },
};

const SlideDown = (props: SlideProps) => <Slide {...props} direction="down" />;

const SnackbarProvider = ({ children }: ProviderProps) => {
  const [snackPack, setSnackPack] = useState<readonly SnackbarMessage[]>([]);
  const [{ messageInfo, open }, setState] = useState(defaultState);
  const { t } = useTranslation();

  const addWarningAlert = useCallback(
    (message: string, autoHideDuration = DEFAULT_AUTO_HIDE_DURATION) =>
      setSnackPack((prev) => [
        ...prev,
        {
          message,
          autoHideDuration,
          severity: "warning",
          key: new Date().getTime(),
        },
      ]),
    [],
  );

  const addSuccessAlert = useCallback(
    (message: string, autoHideDuration = DEFAULT_AUTO_HIDE_DURATION) =>
      setSnackPack((prev) => [
        ...prev,
        {
          message,
          autoHideDuration,
          severity: "success",
          key: new Date().getTime(),
        },
      ]),
    [],
  );

  const addErrorAlert = useCallback(
    (message: string, autoHideDuration = DEFAULT_AUTO_HIDE_DURATION) =>
      setSnackPack((prev) => [
        ...prev,
        {
          message,
          autoHideDuration,
          severity: "error",
          key: new Date().getTime(),
        },
      ]),
    [],
  );

  const addChangesSavedAlert = useCallback(
    () => addSuccessAlert(t("alerts.changesSaved")),
    [addSuccessAlert],
  );

  const value = useMemo(
    () => ({
      addSuccessAlert,
      addErrorAlert,
      addChangesSavedAlert,
      addWarningAlert,
    }),
    [addSuccessAlert, addErrorAlert, addChangesSavedAlert, addWarningAlert],
  );

  useEffect(() => {
    if (snackPack.length && !messageInfo) {
      // Set a new snack when we don't have an active one
      setState({ open: true, messageInfo: snackPack[0] });
      setSnackPack((prev) => prev.slice(1));
    } else if (snackPack.length && messageInfo && open) {
      // Close an active snack when a new one is added
      // setState((prev) => ({ ...prev, open: false }));
    }
  }, [snackPack, messageInfo, open]);

  const handleClose = (
    _event: React.SyntheticEvent | Event,
    reason?: string,
  ) => {
    if (reason === "clickaway") {
      return;
    }
    setState((prev) => ({ ...prev, open: false }));
  };

  const handleExited = () => {
    setState((prev) => ({ ...prev, messageInfo: undefined }));
  };

  const tone = messageInfo ? TONES[messageInfo.severity] : undefined;

  return (
    <SnackbarContext.Provider value={value}>
      {children}
      {messageInfo && tone && (
        <Snackbar
          key={messageInfo.key}
          anchorOrigin={defaultPosition}
          autoHideDuration={messageInfo.autoHideDuration}
          onClose={handleClose}
          open={open}
          sx={{ top: { xxs: 72, md: 84 } }}
          TransitionComponent={SlideDown}
          TransitionProps={{ onExited: handleExited }}
        >
          {/* A compact pill: icon, message, close, and a bar that runs down
              until it hides (paused with the timer while hovered). */}
          <Box
            aria-live={messageInfo.severity === "error" ? "assertive" : "polite"}
            data-testid={`alert-${messageInfo.severity}`}
            role={messageInfo.severity === "error" ? "alert" : "status"}
            sx={{
              alignItems: "center",
              backgroundColor: tone.bg,
              borderRadius: `${RADIUS.lg}px`,
              boxShadow: "0px 12px 24px -6px rgba(16, 24, 40, 0.28)",
              color: "#FFFFFF",
              display: "flex",
              gap: 1.25,
              maxWidth: "420px",
              minWidth: 240,
              overflow: "hidden",
              pl: 1,
              position: "relative",
              pr: 0.5,
              py: 1,
              "&:hover .toast-countdown": { animationPlayState: "paused" },
            }}
          >
            <Box
              aria-hidden
              sx={{
                alignItems: "center",
                backgroundColor: "rgba(255, 255, 255, 0.18)",
                borderRadius: "50%",
                display: "flex",
                flexShrink: 0,
                height: 28,
                justifyContent: "center",
                width: 28,
              }}
            >
              <tone.Icon size={16} strokeWidth={2.25} />
            </Box>
            <Box sx={{ flex: 1, fontSize: 14, fontWeight: 500, lineHeight: "20px", minWidth: 0 }}>
              {messageInfo.message}
            </Box>
            <IconButton
              aria-label={t("close")}
              onClick={handleClose}
              size="small"
              sx={{
                color: "rgba(255, 255, 255, 0.85)",
                flexShrink: 0,
                "&:hover": { backgroundColor: "rgba(255, 255, 255, 0.14)", color: "#FFFFFF" },
                "&.Mui-focusVisible": { outline: "2px solid #FFFFFF" },
              }}
            >
              <X aria-hidden size={16} />
            </IconButton>
            <Box
              aria-hidden
              className="toast-countdown"
              sx={{
                "@keyframes toastCountdown": {
                  from: { transform: "scaleX(1)" },
                  to: { transform: "scaleX(0)" },
                },
                animation: `toastCountdown ${messageInfo.autoHideDuration}ms linear forwards`,
                backgroundColor: "rgba(255, 255, 255, 0.45)",
                bottom: 0,
                height: 3,
                left: 0,
                position: "absolute",
                right: 0,
                transformOrigin: "left",
                "@media (prefers-reduced-motion: reduce)": { animation: "none" },
              }}
            />
          </Box>
        </Snackbar>
      )}
    </SnackbarContext.Provider>
  );
};

function useSnackbar() {
  const context = useContext(SnackbarContext);
  if (context === undefined) {
    throw new Error("useSnackbar must be used within a SnackbarProvider");
  }
  return context;
}

export { SnackbarProvider, useSnackbar };
