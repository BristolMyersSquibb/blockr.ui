import type { ReactElement } from "react";
import type { TabListProps, TabPanelProps, TabProps, TabsProps } from "react-aria-components";
/**
 * The tabs of blockr.ui: React Aria's Tabs (https://react-aria.adobe.com/Tabs),
 * drawn with the theme variables, after the Tabs of React Aria's Tailwind
 * starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Tabs.tsx).
 * It takes the props of React Aria's Tabs.
 * The tabs hold the `TabList`, and a `TabPanel` for each `Tab`, with the same
 * `id` as the tab, which shows while its tab is the one picked.
 * The list sits above the panels, or beside them where the tabs' `orientation`
 * is "vertical".
 * The arrow keys move between the tabs, and pick the tab that they move to,
 * unless the tabs' `keyboardActivation` is "manual".
 */
export declare function Tabs({ className, ...props }: TabsProps): ReactElement;
/**
 * The list of the tabs: React Aria's TabList, which takes the props of React
 * Aria's.
 * It lays the tabs out in a row, or in a column where the tabs' `orientation`
 * is "vertical", and scrolls where they outgrow it.
 */
export declare function TabList<T extends object>({ className, ...props }: TabListProps<T>): ReactElement;
/**
 * A tab of a `TabList`: React Aria's Tab, which takes the props of React
 * Aria's.
 * The picked tab shows on a pill in the brand colour, which slides to the tab
 * that the user picks, but not while the user prefers reduced motion.
 */
export declare function Tab({ className, children, ...props }: TabProps): ReactElement;
/**
 * The panel of a `Tab`: React Aria's TabPanel, which takes the props of React
 * Aria's.
 * It shows while the tab of its `id` is the one picked.
 */
export declare function TabPanel({ className, ...props }: TabPanelProps): ReactElement;
