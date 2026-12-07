// The radio group and the radio of blockr.ui: React Aria's RadioGroup, and its
// RadioField and RadioButton drawn as one radio, drawn with the theme
// variables.

import { useRef } from "react";
import type { ReactElement, ReactNode } from "react";
import { composeRenderProps, RadioButton, RadioField, RadioGroup as AriaRadioGroup } from "react-aria-components";
import type { RadioFieldProps, RadioGroupProps as AriaRadioGroupProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
import { styles } from "../styles/index.ts";
import { Description, FieldError, Label, NotAvailable, Refusal } from "./inputs.tsx";
import { ItemsContext, lacking, useItem, useItems } from "./items.ts";

/** The props of `RadioGroup`: those of React Aria's RadioGroup, and the ones below. */
export interface RadioGroupProps extends Omit<AriaRadioGroupProps, "children"> {
  /** The label above the radios, which the starter kit adds. */
  readonly label?: string;
  /** The description below the radios, which the starter kit adds. */
  readonly description?: string;
  /**
   * What the group says below itself while it is invalid, which the starter
   * kit adds: a text, or a function that gives the text from React Aria's
   * result of the validation.
   */
  readonly errorMessage?: string | ((validation: ValidationResult) => string);
  /** The radios of the group, each a `Radio` with the `value` that it picks. */
  readonly children?: ReactNode;
  /** The string that the group shows and submits, by the values of its radios. */
  readonly bound?: Bound;
  /**
   * Whether the radios may be for older data, as while the request that gives
   * them asks again.
   * A bound group then marks no value that its radios lack.
   */
  readonly outdated?: boolean;
}

/**
 * The radio group of blockr.ui: React Aria's RadioGroup
 * (https://react-aria.adobe.com/RadioGroup), drawn with the theme variables,
 * after the RadioGroup of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/RadioGroup.tsx).
 * It holds its radios, each a `Radio` with the value that it picks and its
 * label as its children.
 * It shows them one below the other, or side by side where its `orientation`
 * is "horizontal".
 *
 * Given `bound`, it shows and edits the string that its `bound` gives, as
 * blockr.ui's other inputs do, by the values of its radios.
 * It submits the user's pick at once.
 * Where none of its radios holds its value, it picks no radio, marks itself
 * invalid and says below itself that the value is not available, as
 * `ComboBox` does, but not while it is `outdated`.
 * The user drops the value by picking a radio.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export function RadioGroup({ bound, outdated = false, ...props }: RadioGroupProps): ReactElement {
  return bound === undefined ? <DrawnGroup {...props} /> : <BoundGroup {...props} bound={bound} outdated={outdated} />;
}

type DrawnGroupProps = Omit<RadioGroupProps, "bound" | "outdated">;

function BoundGroup({
  bound,
  outdated,
  onChange,
  children,
  ...props
}: DrawnGroupProps & { readonly bound: Bound; readonly outdated: boolean }): ReactElement {
  const { known, items } = useItems();
  const held = typeof bound.value === "string" ? bound.value : null;
  const gone = lacking(held === null ? [] : [held], known);
  const marking = !outdated && gone.length > 0;
  return (
    <>
      <DrawnGroup
        {...props}
        value={held}
        isInvalid={props.isInvalid === true || marking}
        onChange={(value) => {
          void bound.commit(value);
          onChange?.(value);
        }}
      >
        <ItemsContext.Provider value={items}>{children}</ItemsContext.Provider>
      </DrawnGroup>
      {marking ? <NotAvailable values={gone} /> : null}
      <Refusal error={bound.error} />
    </>
  );
}

// The label, the radios, the description and the error message.
function DrawnGroup({ label, description, errorMessage, children, className, ...props }: DrawnGroupProps): ReactElement {
  return (
    <AriaRadioGroup {...props} className={composeRenderProps(className, (given) => `bk:group ${styles.field} ${given ?? ""}`)}>
      {label === undefined ? null : <Label>{label}</Label>}
      <div className="bk:flex bk:gap-1.5 bk:group-data-[orientation=horizontal]:flex-row bk:group-data-[orientation=horizontal]:flex-wrap bk:group-data-[orientation=horizontal]:gap-4 bk:group-data-[orientation=vertical]:flex-col">
        {children}
      </div>
      <Description>{description}</Description>
      <FieldError>{errorMessage}</FieldError>
    </AriaRadioGroup>
  );
}

/** The props of `Radio`: those of React Aria's RadioField, and the ones below. */
export interface RadioProps extends Omit<RadioFieldProps, "children"> {
  /** The label, which the radio shows beside its circle. */
  readonly children?: ReactNode;
  /** The description below the radio, which the starter kit adds. */
  readonly description?: string;
}

/**
 * A radio of a `RadioGroup`: React Aria's RadioField and RadioButton, drawn
 * as one, after the Radio of React Aria's Tailwind starter kit.
 * It shows its circle and its label, with its description below them.
 * Inside its group, it picks the `value` that it holds.
 */
export function Radio({ children, description, className, ...props }: RadioProps): ReactElement {
  const ref = useRef<HTMLDivElement>(null);
  // The radio tells its group its value.
  useItem(props.value, ref);
  return (
    <RadioField {...props} ref={ref} className="bk:grid bk:gap-1 bk:font-sans">
      <RadioButton className={composeRenderProps(className, (given) => `bk:group ${RADIO} ${given ?? ""}`)}>
        <span className={CIRCLE} />
        {children}
      </RadioButton>
      <Description className="bk:ml-6">{description}</Description>
    </RadioField>
  );
}

// The classes of the radio and of its circle, whose border thickens in the
// accent colour where the radio is picked, and takes the colour of danger
// where the group is invalid, as where it holds a value that the radios lack.
// React Aria hides the radio's input in a span.
// It positions the span absolutely, against the nearest ancestor that is
// positioned.
// So the radio is positioned itself, as the starter kit's is, and the input
// stays at the radio while a box that holds the radio scrolls.
const RADIO =
  "bk:relative bk:flex bk:w-fit bk:cursor-pointer bk:items-center bk:gap-2 bk:text-sm bk:data-disabled:cursor-default bk:data-disabled:opacity-50";
const CIRCLE =
  "bk:box-border bk:size-4 bk:shrink-0 bk:rounded-full bk:border bk:border-input bk:bg-transparent bk:outline-offset-2 bk:outline-ring bk:transition-[border-width] bk:group-data-focus-visible:outline-2 bk:group-data-selected:border-[5px] bk:group-data-selected:border-primary bk:group-data-invalid:border-destructive";
