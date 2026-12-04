// The disclosure of blockr.ui, React Aria's, drawn with the theme variables,
// after the Disclosure of React Aria's Tailwind starter kit: the disclosure,
// its header and its panel.

import { useContext } from "react";
import type { ReactElement, ReactNode } from "react";
import {
  Button,
  composeRenderProps,
  Disclosure as AriaDisclosure,
  DisclosurePanel as AriaDisclosurePanel,
  DisclosureStateContext,
  Heading,
} from "react-aria-components";
import type { DisclosurePanelProps, DisclosureProps } from "react-aria-components";
import { Icon } from "../icon/index.ts";
import { ChevronRight } from "../vendor/index.ts";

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
export function Disclosure({ className, ...props }: DisclosureProps): ReactElement {
  return <AriaDisclosure {...props} className={composeRenderProps(className, (given) => `${DISCLOSURE} ${given ?? ""}`)} />;
}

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
export function DisclosureHeader({ children, level = 3, className }: DisclosureHeaderProps): ReactElement {
  const expanded = useContext(DisclosureStateContext)?.isExpanded ?? false;
  return (
    <Heading level={level} className={`${HEADING} ${className ?? FACE}`}>
      <Button slot="trigger" className={TRIGGER}>
        <Marker expanded={expanded} />
        {children}
      </Button>
    </Heading>
  );
}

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
export function DisclosurePanel({ className, ...props }: DisclosurePanelProps): ReactElement {
  return <AriaDisclosurePanel {...props} className={composeRenderProps(className, (given) => `${PANEL} ${given ?? ""}`)} />;
}

// The chevron before the header's title.
function Marker({ expanded }: { expanded: boolean }): ReactElement {
  return (
    <span className={`bk:flex bk:shrink-0 bk:transition-transform bk:motion-reduce:transition-none ${expanded ? "bk:rotate-90" : ""}`}>
      <Icon icon={ChevronRight} size={12} />
    </span>
  );
}

const DISCLOSURE = "bk:font-sans";
const HEADING = "bk:m-0 bk:font-sans";
const FACE = "bk:text-base bk:font-semibold";
// The button takes the face of the heading, and fills its width.
const TRIGGER =
  "bk:flex bk:w-full bk:cursor-pointer bk:items-center bk:gap-1.5 bk:rounded-sm bk:border-0 bk:bg-transparent bk:p-0 bk:text-left bk:text-inherit bk:[font:inherit] bk:outline-none bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-offset-2 bk:data-focus-visible:outline-ring bk:data-disabled:cursor-default bk:data-disabled:opacity-50";
const PANEL = "bk:h-(--disclosure-panel-height) bk:overflow-clip bk:motion-safe:transition-[height]";
