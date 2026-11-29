import type { ReactElement, ReactNode } from "react";
import type { DisclosurePanelProps, DisclosureProps } from "react-aria-components";
/**
 * The disclosure of blockr.ui, which shows and hides a panel under its header:
 * React Aria's Disclosure (https://react-aria.adobe.com/Disclosure), drawn with
 * the theme variables, after the Disclosure of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Disclosure.tsx).
 * It takes the props of React Aria's Disclosure, such as `defaultExpanded`, or
 * `isExpanded` and `onExpandedChange` for a caller that keeps whether the
 * disclosure is expanded.
 * A disclosure holds its `DisclosureHeader`, whose button expands and collapses
 * it, and its `DisclosurePanel`, which shows while it is expanded.
 * It may hold more between them, such as what shows whether it is expanded or
 * not.
 * A `DisclosureGroup` keeps one of its disclosures expanded at a time, unless
 * it `allowsMultipleExpanded`.
 */
export declare function Disclosure({ className, ...props }: DisclosureProps): ReactElement;
/** The props of `DisclosureHeader`. */
export interface DisclosureHeaderProps {
    /** The title of the disclosure, which the header's button holds. */
    readonly children: ReactNode;
    /** The level of the header's heading, 3 by default, as for an h3. */
    readonly level?: number;
    /**
     * The classes of the heading, in place of its face, semibold at text-base,
     * which the button takes as well.
     */
    readonly className?: string;
}
/**
 * The header of a `Disclosure`, after the DisclosureHeader of React Aria's
 * Tailwind starter kit: a heading, which holds the button that expands and
 * collapses the disclosure.
 * The button shows the title after a chevron, Lucide's ChevronRight, which
 * points at the title while the disclosure is collapsed, and down while it is
 * expanded, as a browser draws a triangle before the summary of a `<details>`.
 * The button takes the heading's face, in semibold at text-base, or in what
 * the header's `className` gives the heading in place of that.
 */
export declare function DisclosureHeader({ children, level, className }: DisclosureHeaderProps): ReactElement;
/**
 * The panel of a `Disclosure`, which shows while the disclosure is expanded:
 * React Aria's DisclosurePanel, which takes the props of React Aria's.
 * Its height moves as it expands and collapses, but not while the user prefers
 * reduced motion.
 * A collapsed panel keeps what it holds on the page, hidden, where the
 * browser's search in the page still finds it, and a match there expands the
 * disclosure.
 * The panel sets no padding of its own, since its height moves to 0: what it
 * holds sets its own.
 */
export declare function DisclosurePanel({ className, ...props }: DisclosurePanelProps): ReactElement;
