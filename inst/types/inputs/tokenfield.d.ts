import type { ReactElement, Ref } from "react";
import type { TokenFieldProps as AriaTokenFieldProps, TokenFieldValue, TokenInputProps, TokenProps } from "react-aria-components";
/** The props of `TokenField`: those of React Aria's TokenField, and the ones below. */
export interface TokenFieldProps<T extends TokenFieldValue = TokenFieldValue> extends Omit<AriaTokenFieldProps<T>, "children"> {
    /** The label above the box, which the starter kit adds. */
    readonly label?: string;
    /** The description below the box, which the starter kit adds. */
    readonly description?: string;
    /**
     * A ref to the box that the user types into, React Aria's TokenInput, which
     * holds the text and its tokens, as the starter kit adds it.
     */
    readonly inputRef?: Ref<HTMLDivElement>;
    /**
     * The function that draws each token, as a `Token`, which React Aria's
     * TokenInput calls for each token of the field.
     */
    readonly children: TokenInputProps["children"];
}
/**
 * The field of tokens of blockr.ui: React Aria's TokenField and TokenInput
 * (https://react-aria.adobe.com/TokenField), drawn with the theme variables,
 * after the TokenField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TokenField.tsx).
 * It holds text in which tokens sit, such as the names of columns in a
 * formula, in the box of a text field.
 * It draws each token through its children, a function of the token, as a
 * `Token`.
 * A field of tokens takes no `bound`: React Aria keeps its value as the text
 * and the tokens it holds, which a caller turns into what it submits itself.
 */
export declare function TokenField<T extends TokenFieldValue = TokenFieldValue>({ label, description, className, inputRef, children, ...props }: TokenFieldProps<T>): ReactElement;
/**
 * A token of a `TokenField`: React Aria's Token, drawn as a chip with an edge
 * in the brand colour on a quiet fill, which takes the brand colour itself
 * where the user selects it.
 * It takes the props of React Aria's Token.
 */
export declare function Token({ className, ...props }: TokenProps): ReactElement;
