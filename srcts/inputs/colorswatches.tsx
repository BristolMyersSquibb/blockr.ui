// The swatches of blockr.ui, React Aria's ColorSwatch, ColorSwatchPicker and
// ColorSwatchPickerItem, drawn with the theme variables.

import { useContext } from "react";
import type { ReactElement } from "react";
import {
  ColorSwatch as AriaColorSwatch,
  ColorSwatchPicker as AriaColorSwatchPicker,
  ColorSwatchPickerItem as AriaColorSwatchPickerItem,
  composeRenderProps,
} from "react-aria-components";
import type { ColorSwatchPickerItemProps, ColorSwatchPickerProps as AriaColorSwatchPickerProps, ColorSwatchProps } from "react-aria-components";
import type { Bound } from "./bound.ts";
import { Ended, FALLBACK, hex, valueColor } from "./colors.ts";
import { Refusal } from "./inputs.tsx";

/**
 * The swatch of blockr.ui: React Aria's ColorSwatch
 * (https://react-aria.adobe.com/ColorSwatch), which shows a colour, drawn with
 * the theme variables, after the ColorSwatch of React Aria's Tailwind starter
 * kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSwatch.tsx).
 * It takes the props of React Aria's ColorSwatch.
 * A swatch draws its colour over a checkerboard, which shows through a colour
 * that is not opaque.
 * React Aria names it by its colour, such as "light pale green cyan", so that
 * a screen reader says which colour it shows.
 * A swatch is a square of 2rem with rounded corners.
 * The classes that its caller gives go after its own, as on blockr.ui's other
 * components, so a class that sets what one of its own sets, such as another
 * size, wins only with Tailwind's important modifier, as `bk:size-3!`.
 */
export function ColorSwatch({ className, style, ...props }: ColorSwatchProps): ReactElement {
  return (
    <AriaColorSwatch
      {...props}
      className={composeRenderProps(className, (given) => `${SWATCH} ${given ?? ""}`)}
      style={composeRenderProps(style, (given, { color }) => ({
        ...given,
        background: `linear-gradient(${color.toString()}, ${color.toString()}), ${CHECKERBOARD}`,
      }))}
    />
  );
}

/**
 * The props of `ColorSwatchPicker`: those of React Aria's ColorSwatchPicker,
 * and the one below.
 */
export interface ColorSwatchPickerProps extends AriaColorSwatchPickerProps {
  /** The value that the picker shows and submits. */
  readonly bound?: Bound;
}

/**
 * The swatch picker of blockr.ui: React Aria's ColorSwatchPicker
 * (https://react-aria.adobe.com/ColorSwatchPicker), which picks one of the
 * colours that its items show, drawn with the theme variables, after the
 * ColorSwatchPicker of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSwatchPicker.tsx).
 * Its items are `ColorSwatchPickerItem`s.
 * It lays them out in a row that wraps, or in a column where its `layout` is
 * "stack", and marks the item of its colour with a ring.
 *
 * Given `bound`, it shows and picks the colour that its `bound` gives, as
 * blockr.ui's other inputs do: a string of hex, as `ColorField` shows it.
 * It submits the colour that the user picks at once.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * Inside a bound `ColorPicker`, a pick is one that the picker submits.
 */
export function ColorSwatchPicker({ bound, ...props }: ColorSwatchPickerProps): ReactElement {
  return bound === undefined ? <Drawn {...props} /> : <BoundSwatches {...props} bound={bound} />;
}

function BoundSwatches({ bound, onChange, ...props }: AriaColorSwatchPickerProps & { readonly bound: Bound }): ReactElement {
  return (
    <>
      <Drawn
        {...props}
        value={valueColor(bound.value) ?? FALLBACK}
        onChange={(color) => {
          void bound.commit(hex(color));
          onChange?.(color);
        }}
      />
      <Refusal error={bound.error} />
    </>
  );
}

// The picker, which tells a bound ColorPicker around it of each pick.
function Drawn({ className, onChange, ...props }: AriaColorSwatchPickerProps): ReactElement {
  const ended = useContext(Ended);
  return (
    <AriaColorSwatchPicker
      {...props}
      onChange={(color) => {
        onChange?.(color);
        ended?.(color);
      }}
      className={composeRenderProps(className, (given, { layout }) => `${PICKER} ${layout === "stack" ? "bk:flex-col" : "bk:flex-wrap"} ${given ?? ""}`)}
    />
  );
}

/**
 * An item of a `ColorSwatchPicker`: React Aria's ColorSwatchPickerItem, which
 * shows its colour in a `ColorSwatch`.
 * It takes the props of React Aria's ColorSwatchPickerItem, as the `color` that
 * the user picks with it.
 * While the picker's colour is its own, it shows a black ring inside a white
 * one, which shows on any colour, with their colours swapped in dark mode.
 */
export function ColorSwatchPickerItem({ className, ...props }: ColorSwatchPickerItemProps): ReactElement {
  return (
    <AriaColorSwatchPickerItem {...props} className={composeRenderProps(className, (given) => `${ITEM} ${given ?? ""}`)}>
      {({ isSelected }) => (
        <>
          <ColorSwatch />
          {isSelected ? <div className={SELECTED} /> : null}
        </>
      )}
    </AriaColorSwatchPickerItem>
  );
}

// The classes of a swatch, of the picker and of its items. The checkerboard
// is the starter kit's, two greys of 8 pixels.
const SWATCH = "bk:box-border bk:size-8 bk:shrink-0 bk:rounded-md bk:border bk:border-border";
const CHECKERBOARD = "repeating-conic-gradient(#ccc 0% 25%, white 0% 50%) 50% / 16px 16px";
const PICKER = "bk:flex bk:gap-1";
const ITEM =
  "bk:relative bk:cursor-pointer bk:rounded-sm bk:outline-none bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-offset-2 bk:data-focus-visible:outline-ring bk:data-disabled:cursor-default bk:data-disabled:opacity-50";
// The ring of the item picked: a black ring inside a white one, which shows on
// any colour, and their colours swapped in dark mode.
const SELECTED =
  "bk:absolute bk:top-0 bk:left-0 bk:box-border bk:size-full bk:rounded-md bk:border-2 bk:border-black bk:outline-2 bk:-outline-offset-4 bk:outline-white bk:dark:border-white bk:dark:outline-black bk:forced-color-adjust-none";
