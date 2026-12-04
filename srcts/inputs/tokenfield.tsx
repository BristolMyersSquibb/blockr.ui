// The field of tokens of blockr.ui: React Aria's TokenField, TokenInput and
// Token, drawn with the theme variables.

import type { ReactElement, Ref } from "react";
import { composeRenderProps, Token as AriaToken, TokenField as AriaTokenField, TokenInput } from "react-aria-components";
import type { TokenFieldProps as AriaTokenFieldProps, TokenFieldValue, TokenInputProps, TokenProps } from "react-aria-components";
import { styles } from "../styles/index.ts";
import { Description, Label } from "./inputs.tsx";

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
export function TokenField<T extends TokenFieldValue = TokenFieldValue>({
  label,
  description,
  className,
  inputRef,
  children,
  ...props
}: TokenFieldProps<T>): ReactElement {
  return (
    <AriaTokenField {...props} className={composeRenderProps(className, (given) => `${styles.field} ${given ?? ""}`)}>
      {label === undefined ? null : <Label>{label}</Label>}
      <TokenInput ref={inputRef} className={INPUT}>
        {children}
      </TokenInput>
      {description === undefined ? null : <Description>{description}</Description>}
    </AriaTokenField>
  );
}

/**
 * A token of a `TokenField`: React Aria's Token, drawn as a chip with an edge
 * in the brand colour on a quiet fill, which takes the brand colour itself
 * where the user selects it.
 * It takes the props of React Aria's Token.
 */
export function Token({ className, ...props }: TokenProps): ReactElement {
  return <AriaToken {...props} className={composeRenderProps(className, (given) => `${TOKEN} ${given ?? ""}`)} />;
}

// The classes of the box, a text field's, and of a token.
const INPUT =
  "bk:box-border bk:min-h-7.5 bk:w-full bk:rounded-md bk:border bk:border-input bk:bg-transparent bk:px-2 bk:py-1 bk:font-sans bk:text-sm bk:outline-none bk:data-focused:outline-solid bk:data-focused:outline-2 bk:data-focused:outline-offset-1 bk:data-focused:outline-ring bk:data-disabled:opacity-50";
const TOKEN =
  "bk:mx-0.5 bk:inline-flex bk:h-5 bk:cursor-default bk:items-center bk:whitespace-nowrap bk:rounded-sm bk:border bk:border-primary bk:bg-muted bk:px-1.5 bk:text-xs bk:data-selected:bg-primary bk:data-selected:text-primary-foreground";
