import type { ReactElement } from "react";
import type { LinkProps as AriaLinkProps } from "react-aria-components";
/** The props of `Link`: those of React Aria's Link, and the one below. */
export interface LinkProps extends AriaLinkProps {
    /**
     * The look of the link, after the starter kit's `variant`: "primary", the
     * default, in the text of the brand colour, `primary-text`, the colour of a
     * link, or "secondary", in the colour of the text around it.
     */
    readonly variant?: "primary" | "secondary";
}
/**
 * The link of blockr.ui: React Aria's Link (https://react-aria.adobe.com/Link),
 * drawn with the theme variables, after the Link of React Aria's Tailwind
 * starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Link.tsx).
 * It takes the props of React Aria's Link, and the starter kit's `variant`.
 * It is underlined, more faintly until the pointer rests on it.
 * Given an `href`, it is an `<a>` that goes there, and otherwise an element of
 * the role link, whose `onPress` acts.
 * A disabled link is not underlined, and does nothing.
 */
export declare function Link({ variant, className, ...props }: LinkProps): ReactElement;
