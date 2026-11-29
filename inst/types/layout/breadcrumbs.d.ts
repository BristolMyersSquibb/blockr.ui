import type { ReactElement } from "react";
import type { BreadcrumbProps as AriaBreadcrumbProps, BreadcrumbsProps } from "react-aria-components";
import type { LinkProps } from "./link.tsx";
/**
 * The breadcrumbs of blockr.ui: React Aria's Breadcrumbs
 * (https://react-aria.adobe.com/Breadcrumbs), drawn with the theme variables,
 * after the Breadcrumbs of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Breadcrumbs.tsx).
 * It takes the props of React Aria's Breadcrumbs.
 * The breadcrumbs lay out their breadcrumbs, each a `Breadcrumb`, in a row,
 * which wraps, with a chevron after each but the last, which is the current
 * one.
 * A breadcrumb with an `href` goes there.
 * Without one, the breadcrumbs' `onAction` acts on it, given its `id`.
 * The current breadcrumb does nothing.
 * A UI puts the breadcrumbs in a landmark of the role navigation, which names
 * what they lead through, as in `<nav aria-label="Directory">`.
 */
export declare function Breadcrumbs<T extends object>({ className, ...props }: BreadcrumbsProps<T>): ReactElement;
/**
 * The props of `Breadcrumb`: those of React Aria's Breadcrumb, such as its
 * `id`, and those of blockr.ui's `Link`, such as its `href`, but not its
 * `variant`.
 */
export type BreadcrumbProps = AriaBreadcrumbProps & Omit<LinkProps, "className" | "variant" | "id">;
/**
 * A breadcrumb of `Breadcrumbs`: React Aria's Breadcrumb, which draws its text
 * in blockr.ui's `Link`, in the colour of the text around it.
 * Its `id` names it to the breadcrumbs, as the key of an item of a collection.
 * It goes on no element, so that two breadcrumbs of one id on the page do not
 * share an id there.
 */
export declare function Breadcrumb({ className, id, ...props }: BreadcrumbProps): ReactElement;
