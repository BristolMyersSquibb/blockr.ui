// The colour field of blockr.ui, React Aria's ColorField, drawn with the theme
// variables, which edits a colour as the text of its hex.

import { useContext, useState } from "react";
import type { InputEventHandler, ReactElement } from "react";
import { ColorField as AriaColorField, composeRenderProps, Input, parseColor } from "react-aria-components";
import type { ColorFieldProps as AriaColorFieldProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
import { styles } from "../styles/index.ts";
import { Ended, hex, valueColor } from "./colors.ts";
import { Description, FieldError, Label, Refusal } from "./inputs.tsx";

/**
 * The props of `ColorField`: those of React Aria's ColorField, the label, the
 * description and the error message that React Aria's Tailwind starter kit
 * adds, and the one below.
 */
export interface ColorFieldProps extends AriaColorFieldProps {
  /** The label of the field, which it shows above its box. */
  readonly label?: string;
  /** The description of the field, which it shows below its box in muted text. */
  readonly description?: string | null;
  /**
   * The message that the field shows below itself while it is invalid, or the
   * function that writes the message from React Aria's validation.
   */
  readonly errorMessage?: string | ((validation: ValidationResult) => string);
  /** The value that the field shows and submits. */
  readonly bound?: Bound;
}

/**
 * The colour field of blockr.ui: React Aria's ColorField
 * (https://react-aria.adobe.com/ColorField), drawn with the theme variables, which edits a
 * colour as the text of its hex, as "#66C2A5".
 * It is drawn after the ColorField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorField.tsx).
 * React Aria reports a colour only as the user leaves the field or presses
 * Enter, or steps the colour by an arrow key, and writes the hex anew then.
 *
 * Given `bound`, it shows and edits the colour that its `bound` gives, as
 * blockr.ui's other inputs do: a string of hex, as "#66C2A5", or as
 * "#66C2A580" where the colour is not opaque, which R reads as a colour too.
 * It submits the colour as React Aria reports it.
 * The hex holds no alpha, so the field keeps the alpha of the colour it showed.
 * Where the user clears the field, or leaves it with no colour that React Aria
 * reads, it shows the colour of its `bound` again and submits nothing.
 * While the user types, the field keeps showing the colour that it showed as
 * the user started, until the user leaves the field or presses Enter.
 * React Aria would otherwise write a colour that the host announces meanwhile
 * over the text that the user typed.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * Inside a bound `ColorPicker`, a colour that it reports is one that the
 * picker submits.
 */
export function ColorField({ bound, ...props }: ColorFieldProps): ReactElement {
  return bound === undefined ? <Drawn {...props} /> : <BoundField {...props} bound={bound} />;
}

type DrawnProps = Omit<ColorFieldProps, "bound"> & {
  // What the user typed, as the text input hears each keystroke.
  readonly onInput?: InputEventHandler<HTMLInputElement>;
};

function BoundField({ bound, onChange, onBlur, ...props }: DrawnProps & { readonly bound: Bound }): ReactElement {
  const value = valueColor(bound.value);
  // The colour that the field showed as the user started to type.
  const [typing, setTyping] = useState<{ readonly value: string | undefined } | null>(null);
  const shown = typing === null ? value : typing.value;
  return (
    <>
      <Drawn
        {...props}
        value={shown ?? null}
        onInput={() => {
          setTyping((now) => now ?? { value: shown });
        }}
        onChange={(color) => {
          setTyping(null);
          if (color !== null) {
            const alpha = shown === undefined ? 1 : parseColor(shown).getChannelValue("alpha");
            void bound.commit(hex(color.withChannelValue("alpha", alpha)));
          }
          onChange?.(color);
        }}
        onBlur={(event) => {
          setTyping(null);
          onBlur?.(event);
        }}
      />
      <Refusal error={bound.error} />
    </>
  );
}

// The label, the field, the description and the error message.
// The field tells a bound ColorPicker around it of each colour it reports.
function Drawn({ label, description, errorMessage, className, onChange, onInput, ...props }: DrawnProps): ReactElement {
  const ended = useContext(Ended);
  return (
    <AriaColorField
      {...props}
      onChange={(color) => {
        onChange?.(color);
        if (color !== null) ended?.(color);
      }}
      className={composeRenderProps(className, (given) => `${styles.field} ${given ?? ""}`)}
    >
      {label === undefined ? null : <Label>{label}</Label>}
      <Input onInput={onInput} className={styles.box} />
      {/* React Aria names the description of the field only where the
          element is there from the start, so it is there while empty too. */}
      <Description>{description}</Description>
      <FieldError>{errorMessage}</FieldError>
    </AriaColorField>
  );
}
