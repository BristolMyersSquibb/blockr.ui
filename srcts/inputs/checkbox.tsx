// The checkbox and the checkbox group of blockr.ui: React Aria's
// CheckboxField and CheckboxButton, drawn as one, and its CheckboxGroup, drawn
// with the theme variables.

import { useRef } from "react";
import type { ReactElement, ReactNode } from "react";
import { strings } from "./json.ts";
import {
  CheckboxButton,
  CheckboxField,
  CheckboxGroup as AriaCheckboxGroup,
  composeRenderProps,
} from "react-aria-components";
import type { CheckboxFieldProps, CheckboxGroupProps as AriaCheckboxGroupProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
import { styles } from "../styles/index.ts";
import { Icon } from "../icon/index.ts";
import { Check, Minus } from "../vendor/index.ts";
import { Description, FieldError, Label, NotAvailable, Refusal } from "./inputs.tsx";
import { held, inOrder, ItemsContext, lacking, merged, useItem, useItems } from "./items.ts";

/** The props of `Checkbox`: those of React Aria's CheckboxField, and the ones below. */
export interface CheckboxProps extends Omit<CheckboxFieldProps, "children"> {
  /** The label, which the checkbox shows beside its box. */
  readonly children?: ReactNode;
  /** The description below the checkbox, which the starter kit adds. */
  readonly description?: string;
  /**
   * What the checkbox says below itself while it is invalid, which the starter
   * kit adds: a text, or a function that gives the text from React Aria's
   * result of the validation.
   */
  readonly errorMessage?: string | ((validation: ValidationResult) => string);
  /** The boolean that the checkbox shows and submits. */
  readonly bound?: Bound;
}

/**
 * The checkbox of blockr.ui: React Aria's CheckboxField and CheckboxButton
 * (https://react-aria.adobe.com/Checkbox), drawn as one with the theme
 * variables, after the Checkbox of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Checkbox.tsx).
 * It holds its label as its children.
 * Its box shows a check where the checkbox is checked, and a dash where its
 * `isIndeterminate` makes it neither.
 * Inside a `CheckboxGroup`, it picks the `value` that it holds.
 *
 * Given `bound`, it shows and edits the boolean that its `bound` gives, as
 * blockr.ui's other inputs do.
 * It submits the user's pick at once, and says below itself why its last
 * submit was refused, the `error` of its `bound`.
 */
export function Checkbox({ bound, ...props }: CheckboxProps): ReactElement {
  return bound === undefined ? <DrawnCheckbox {...props} /> : <BoundCheckbox {...props} bound={bound} />;
}

type DrawnCheckboxProps = Omit<CheckboxProps, "bound">;

function BoundCheckbox({ bound, onChange, ...props }: DrawnCheckboxProps & { readonly bound: Bound }): ReactElement {
  return (
    <>
      <DrawnCheckbox
        {...props}
        isSelected={bound.value === true}
        onChange={(selected) => {
          void bound.commit(selected);
          onChange?.(selected);
        }}
      />
      <Refusal error={bound.error} />
    </>
  );
}

// The box and the label, the description and the error message.
// Inside a group, the checkbox tells the group its value.
function DrawnCheckbox({ children, description, errorMessage, className, ...props }: DrawnCheckboxProps): ReactElement {
  const ref = useRef<HTMLDivElement>(null);
  useItem(props.value, ref);
  return (
    <CheckboxField {...props} ref={ref} className="bk:grid bk:gap-1 bk:font-sans">
      <CheckboxButton className={composeRenderProps(className, (given) => `bk:group ${CHECK} ${given ?? ""}`)}>
        {composeRenderProps(children, (children, { isSelected, isIndeterminate }) => (
          <>
            <span className={BOX}>{isIndeterminate ? <Icon icon={Minus} size={12} /> : isSelected ? <Icon icon={Check} size={12} /> : null}</span>
            {children}
          </>
        ))}
      </CheckboxButton>
      {/* React Aria names the description of the checkbox only where the
          element is there from the start, so it is there while empty too. */}
      <Description className="bk:ml-6">{description}</Description>
      <FieldError className="bk:ml-6">{errorMessage}</FieldError>
    </CheckboxField>
  );
}

/** The props of `CheckboxGroup`: those of React Aria's CheckboxGroup, and the ones below. */
export interface CheckboxGroupProps extends Omit<AriaCheckboxGroupProps, "children"> {
  /** The label above the checkboxes, which the starter kit adds. */
  readonly label?: string;
  /** The description below the checkboxes, which the starter kit adds. */
  readonly description?: string;
  /**
   * What the group says below itself while it is invalid, which the starter
   * kit adds: a text, or a function that gives the text from React Aria's
   * result of the validation.
   */
  readonly errorMessage?: string | ((validation: ValidationResult) => string);
  /** The checkboxes of the group, each a `Checkbox` with the `value` that it picks. */
  readonly children?: ReactNode;
  /** The array of strings that the group shows and submits, by the values of its checkboxes. */
  readonly bound?: Bound;
  /**
   * Whether the checkboxes may be for older data, as while the request that
   * gives them asks again.
   * A bound group then marks no value that its checkboxes lack.
   */
  readonly outdated?: boolean;
  /**
   * Whether a bound group submits its picks in the order of its checkboxes,
   * as for severities, rather than in the order the user picked them.
   */
  readonly ordered?: boolean;
}

/**
 * The checkbox group of blockr.ui: React Aria's CheckboxGroup
 * (https://react-aria.adobe.com/CheckboxGroup), drawn with the theme
 * variables, after the CheckboxGroup of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/CheckboxGroup.tsx).
 * It holds its checkboxes, one below the other, each a `Checkbox` with the
 * value that it picks.
 *
 * Given `bound`, it shows and edits the array of strings that its `bound`
 * gives, as blockr.ui's other inputs do, by the values of its checkboxes.
 * It submits the user's pick at once, built from the value that the host
 * holds then, through `Bound.get()`, so that it keeps a string that another
 * user added in the meantime.
 * It submits its picks in the order the user picked them, after those the
 * value holds, or where `ordered`, in the order of its checkboxes, as for
 * severities.
 * It draws no checkbox for a value that none of its checkboxes holds.
 * It marks itself invalid and says below itself which values are not
 * available, as `ComboBox` does, beside a button, Remove, which submits the
 * value without them, but not while it is `outdated`.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export function CheckboxGroup({ bound, outdated = false, ordered = false, ...props }: CheckboxGroupProps): ReactElement {
  return bound === undefined ? (
    <DrawnGroup {...props} />
  ) : (
    <BoundGroup {...props} bound={bound} outdated={outdated} ordered={ordered} />
  );
}

type DrawnGroupProps = Omit<CheckboxGroupProps, "bound" | "outdated" | "ordered">;

function BoundGroup({
  bound,
  outdated,
  ordered,
  onChange,
  children,
  ...props
}: DrawnGroupProps & { readonly bound: Bound; readonly outdated: boolean; readonly ordered: boolean }): ReactElement {
  const { known, items } = useItems();
  const shown = strings(bound.value);
  const gone = lacking(shown, known);
  const marking = !outdated && gone.length > 0;
  return (
    <>
      <DrawnGroup
        {...props}
        value={[...shown]}
        isInvalid={props.isInvalid === true || marking}
        onChange={(picks) => {
          const value = merged(strings(bound.get()), shown, picks);
          if (value !== null) void bound.commit(ordered && known !== null ? inOrder(value, known) : value);
          onChange?.(picks);
        }}
      >
        <ItemsContext.Provider value={items}>{children}</ItemsContext.Provider>
      </DrawnGroup>
      {marking ? (
        <NotAvailable
          values={gone}
          onRemove={() => {
            void bound.commit(held(strings(bound.get()), known));
          }}
        />
      ) : null}
      <Refusal error={bound.error} />
    </>
  );
}

// The label, the checkboxes, the description and the error message.
function DrawnGroup({ label, description, errorMessage, children, className, ...props }: DrawnGroupProps): ReactElement {
  return (
    <AriaCheckboxGroup {...props} className={composeRenderProps(className, (given) => `${styles.field} ${given ?? ""}`)}>
      {label === undefined ? null : <Label>{label}</Label>}
      <div className="bk:grid bk:gap-1.5">{children}</div>
      <Description>{description}</Description>
      <FieldError>{errorMessage}</FieldError>
    </AriaCheckboxGroup>
  );
}

// The classes of the checkbox and of its box.
// The box is outlined as a field is, and takes the brand colour where the
// checkbox is checked or neither, with its check or its dash in the colour of
// what sits on the brand colour.
// It takes the colour of an error where it is invalid, as where its group
// holds a value that none of its checkboxes holds.
// React Aria hides the checkbox's input in a span.
// It positions the span absolutely, against the nearest ancestor that is
// positioned.
// So the checkbox is positioned itself, as the starter kit's is, and the input
// stays at the checkbox while a box that holds the checkbox scrolls.
const CHECK =
  "bk:relative bk:flex bk:w-fit bk:cursor-pointer bk:items-center bk:gap-2 bk:text-sm bk:data-disabled:cursor-default bk:data-disabled:opacity-50";
const BOX =
  "bk:box-border bk:flex bk:size-4 bk:shrink-0 bk:items-center bk:justify-center bk:rounded-sm bk:border bk:border-input bk:bg-transparent bk:outline-offset-2 bk:outline-ring bk:group-data-focus-visible:outline-2 bk:group-data-selected:border-primary bk:group-data-selected:bg-primary bk:group-data-selected:text-primary-foreground bk:group-data-indeterminate:border-primary bk:group-data-indeterminate:bg-primary bk:group-data-indeterminate:text-primary-foreground bk:group-data-invalid:border-destructive bk:group-data-selected:group-data-invalid:bg-destructive";
