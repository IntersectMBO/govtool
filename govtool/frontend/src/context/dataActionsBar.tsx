import React, {
  createContext,
  useContext,
  useState,
  useCallback,
  Dispatch,
  SetStateAction,
  useEffect,
  useMemo,
  FC,
  useRef,
} from "react";
import { useLocation } from "react-router";

import { useDebounce } from "@hooks";
import { GOVERNANCE_ACTION_TYPE_PARAM, PATHS } from "@/consts/paths";

interface DataActionsBarContextType {
  isAdjusting: boolean;
  chosenFilters: string[];
  chosenFiltersLength: number;
  chosenSorting: string;
  closeFilters: () => void;
  closeSorts: () => void;
  debouncedSearchText: string;
  filtersOpen: boolean;
  searchText: string;
  lastPath: string;
  /**
   * The DRep directory's sort, filters and search in memory are the ones the
   * user left it with: the directory was on screen, and only DRep pages were
   * opened since. A DRep page opened directly (a shared link, a bookmark, a
   * reload) never held them, so the directory then starts from what it remembers.
   */
  isDRepDirectoryViewKept: boolean;
  setChosenFilters: Dispatch<SetStateAction<string[]>>;
  setChosenSorting: Dispatch<SetStateAction<string>>;
  setFiltersOpen: Dispatch<SetStateAction<boolean>>;
  setSearchText: Dispatch<SetStateAction<string>>;
  setSortOpen: Dispatch<SetStateAction<boolean>>;
  sortOpen: boolean;
}

const GA_DETAILS_PATHNAME = /^\/actions\/gov_action1[0-9a-z]+$/;

/**
 * Each list's sort and filters are remembered in localStorage under its path
 * (a type's list includes its `type`), so a reload or a later visit opens the
 * list as the user left it. Search text is not remembered.
 */
const LIST_VIEW_STORAGE_PREFIX = "list_view:";

type ListView = { sort: string; filters: string[] };

const readListView = (list: string): ListView | undefined => {
  try {
    const raw = window.localStorage.getItem(LIST_VIEW_STORAGE_PREFIX + list);
    if (!raw) return undefined;
    const { sort, filters } = JSON.parse(raw) as Partial<ListView>;
    if (
      typeof sort !== "string" ||
      !Array.isArray(filters) ||
      !filters.every((filter) => typeof filter === "string")
    ) {
      return undefined;
    }
    return { sort, filters };
  } catch {
    return undefined;
  }
};

const writeListView = (list: string, view: ListView) => {
  try {
    const key = LIST_VIEW_STORAGE_PREFIX + list;
    if (view.sort === "" && view.filters.length === 0) {
      window.localStorage.removeItem(key);
    } else {
      window.localStorage.setItem(key, JSON.stringify(view));
    }
  } catch {
    // Storage can be unavailable (private mode); the choice then lasts the visit.
  }
};

const DataActionsBarContext = createContext<
  DataActionsBarContextType | undefined
>(undefined);
DataActionsBarContext.displayName = "DataActionsBarContext";

interface ProviderProps {
  children: React.ReactNode;
}

const DataActionsBarProvider: FC<ProviderProps> = ({ children }) => {
  const isAdjusting = useRef<boolean>(false);
  const [searchText, setSearchText] = useState<string>("");
  const debouncedSearchText = useDebounce(searchText.trim(), 300);
  const [filtersOpen, setFiltersOpen] = useState<boolean>(false);
  const [chosenFilters, setChosenFilters] = useState<string[]>([]);
  const [sortOpen, setSortOpen] = useState<boolean>(false);
  const [chosenSorting, setChosenSorting] = useState<string>("");
  const [lastPath, setLastPath] = useState<string>("");
  const [isDRepDirectoryViewKept, setIsDRepDirectoryViewKept] = useState(false);

  // One type's list (/actions?type=…) counts as a page of its own.
  const { pathname: locationPathname, search } = useLocation();
  const type = new URLSearchParams(search).get(GOVERNANCE_ACTION_TYPE_PARAM);
  const pathname = type
    ? `${locationPathname}?${GOVERNANCE_ACTION_TYPE_PARAM}=${type}`
    : locationPathname;

  const closeFilters = useCallback(() => {
    setFiltersOpen(false);
  }, []);

  const closeSorts = useCallback(() => {
    setSortOpen(false);
  }, []);

  // Clears the search and opens `list` with its remembered sort and filters.
  const resetState = useCallback((list: string) => {
    const saved = readListView(list);
    setSearchText("");
    setChosenFilters(saved?.filters ?? []);
    setChosenSorting(saved?.sort ?? "");
    isAdjusting.current = false;
  }, []);

  const typeListPath = `${PATHS.governanceActions}?${GOVERNANCE_ACTION_TYPE_PARAM}=`;
  const userMovedToDifferentAppArea =
    pathname !== lastPath &&
    (!pathname.startsWith(lastPath) || lastPath === "" || lastPath === "/");
  const userOpenedGADetails = GA_DETAILS_PATHNAME.test(pathname);
  const userOpenedGADetailsFromCategoryPage =
    userOpenedGADetails && lastPath.startsWith(typeListPath);
  const userMovedFromGAListToCategoryPage =
    lastPath === PATHS.governanceActions && pathname.startsWith(typeListPath);
  const userMovedFromGADetailsToListOrCategoryPage =
    (GA_DETAILS_PATHNAME.test(lastPath) &&
      pathname.startsWith(PATHS.governanceActions)) ||
    pathname.startsWith(typeListPath);
  const isSearchOrFilterSet =
    debouncedSearchText.length > 0 ||
    chosenSorting !== "" ||
    chosenFilters.length > 0;

  const isDRepDirectoryList = pathname === PATHS.dRepDirectory;
  const isInDRepDirectory =
    isDRepDirectoryList || pathname.startsWith(`${PATHS.dRepDirectory}/`);

  useEffect(() => {
    isAdjusting.current = true;
    if (!isInDRepDirectory) setIsDRepDirectoryViewKept(false);
    if (userOpenedGADetails) {
      return;
    }

    if (userMovedFromGADetailsToListOrCategoryPage && isSearchOrFilterSet) {
      isAdjusting.current = false;
      return;
    }

    if (isInDRepDirectory) {
      if (isDRepDirectoryList) {
        // The directory sets its own defaults on entry (child effects run
        // first); a remembered choice replaces them.
        const saved = !isDRepDirectoryViewKept && readListView(pathname);
        if (saved) {
          setChosenFilters(saved.filters);
          setChosenSorting(saved.sort);
        }
        setIsDRepDirectoryViewKept(true);
      }
      return;
    }

    if (
      (userMovedToDifferentAppArea && !userOpenedGADetailsFromCategoryPage) ||
      userMovedFromGAListToCategoryPage
    ) {
      resetState(pathname);
    }
  }, [pathname, resetState]);

  useEffect(() => {
    setLastPath(pathname);
  }, [pathname, searchText, chosenFilters, chosenSorting]);

  // Saves under the list on screen when the choice changes. The path is read
  // from a ref so that a navigation, which changes the path a render before
  // the choice is reset, never files one list's choice under another.
  const listRef = useRef(pathname);
  listRef.current = pathname;
  const isFirstRender = useRef(true);
  useEffect(() => {
    if (isFirstRender.current) {
      isFirstRender.current = false;
      return;
    }
    if (GA_DETAILS_PATHNAME.test(listRef.current)) return;
    writeListView(listRef.current, {
      sort: chosenSorting,
      filters: chosenFilters,
    });
  }, [chosenSorting, chosenFilters]);

  const contextValue = useMemo(
    () => ({
      isAdjusting: isAdjusting.current,
      chosenFilters,
      chosenFiltersLength: chosenFilters.length,
      chosenSorting,
      closeFilters,
      closeSorts,
      debouncedSearchText,
      filtersOpen,
      searchText,
      lastPath,
      isDRepDirectoryViewKept,
      setChosenFilters,
      setChosenSorting,
      setFiltersOpen,
      setSearchText,
      setSortOpen,
      sortOpen,
    }),
    [
      chosenFilters,
      chosenSorting,
      debouncedSearchText,
      filtersOpen,
      searchText,
      sortOpen,
      closeFilters,
      closeSorts,
      isDRepDirectoryViewKept,
      pathname,
    ],
  );

  return (
    <DataActionsBarContext.Provider value={contextValue}>
      {children}
    </DataActionsBarContext.Provider>
  );
};

function useDataActionsBar() {
  const context = useContext(DataActionsBarContext);
  if (!context) {
    throw new Error(
      "useDataActionsBar must be used within a DataActionsBarProvider",
    );
  }
  return context;
}

export {
  DataActionsBarProvider,
  readListView as getRememberedListView,
  useDataActionsBar,
};
