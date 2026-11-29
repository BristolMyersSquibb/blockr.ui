// The part of React Aria that blockr.ui's layout offers as it is, as core's
// React SDK offered it.
// It is declared here, rather than exported from react-aria-components, so
// that it carries a comment of blockr.ui's, which TypeDoc and an editor show.

import { DisclosureGroup as AriaDisclosureGroup } from "react-aria-components";

/**
 * React Aria's DisclosureGroup (https://react-aria.adobe.com/DisclosureGroup),
 * which groups the `Disclosure`s that it holds, as an accordion does.
 * It expands one of them at a time, or several where its
 * `allowsMultipleExpanded` is true.
 */
export const DisclosureGroup = AriaDisclosureGroup;
