import type { ReactElement, ReactNode } from "react";
import type { FieldErrorProps, LabelProps, TextProps } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The controls of a UI, one below the other, as Shopify's Polaris names the
 * component that does the same
 * (https://github.com/Shopify/polaris/blob/3f7954ae42fabf26d63cee68c23ceebfd7ef0972/polaris-react/src/components/FormLayout/FormLayout.tsx#L18).
 * It pairs with `Form` without being it: `Form` is React Aria's form element
 * with its validation, while `FormLayout` only arranges controls, so a block's
 * UI uses it without a form.
 * It lays out its `children` in a grid, with a gap between them.
 */
export declare function FormLayout({ children }: {
    children: ReactNode;
}): ReactElement;
/**
 * A label that holds its input, so that it needs no id, as a block's UI may be
 * mounted in several places at once.
 * It shows its `label` above the input, which it holds as its `children`.
 */
export declare function Field({ label, children }: {
    label: string;
    children: ReactNode;
}): ReactElement;
/**
 * The label of a field: React Aria's Label, drawn with the theme variables,
 * after the Label of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Field.tsx).
 * It takes the props of React Aria's Label.
 * The inputs of blockr.ui draw their labels with it.
 * Outside a field, it names what an element points at through
 * `aria-labelledby`, such as a group of controls.
 */
export declare function Label({ className, ...props }: LabelProps): ReactElement;
/**
 * The description of a field: React Aria's `Text` in the slot "description",
 * drawn in muted text, after the Description of React Aria's Tailwind starter
 * kit.
 * It takes the props of React Aria's Text.
 * The inputs of blockr.ui draw their descriptions with it.
 * React Aria names a field's description only where the element is there from
 * the start.
 * So a field draws its description while empty too, and the description is
 * hidden then.
 */
export declare function Description({ className, ...props }: TextProps): ReactElement;
/**
 * The error of a field: React Aria's FieldError, which shows only while the
 * field is invalid, in the colour of an error, after the FieldError of React
 * Aria's Tailwind starter kit.
 * It takes the props of React Aria's FieldError.
 * The inputs of blockr.ui draw their errors with it.
 */
export declare function FieldError({ className, ...props }: FieldErrorProps): ReactElement;
export declare function NotAvailable({ values, onRemove, }: {
    readonly values: readonly string[];
    readonly onRemove?: () => void;
}): ReactElement | null;
export declare function Refusal({ error }: {
    error: string | null;
}): ReactElement | null;
export declare function useTyped(bound: Bound): [string | null, (text: string | null) => void];
