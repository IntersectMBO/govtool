import { Locator } from "@playwright/test";

/**
 * Opens a sort menu (SortSelect) unless it is already open. A choice closes
 * the menu, and its radios stay in the page for the closing transition
 * (about a second), so checking a radio's visibility mistakes a closing menu
 * for an open one and clicks a radio that is about to go. The button's
 * aria-expanded changes as soon as the menu starts to close.
 */
export async function openSortMenu(sortButton: Locator) {
  if ((await sortButton.getAttribute("aria-expanded")) !== "true") {
    await sortButton.click();
  }
}
