import type { ReactElement, ReactNode } from "react";
import type { ToggleButtonGroupProps as AriaToggleButtonGroupProps, ToggleButtonProps as AriaToggleButtonProps } from "react-aria-components";
import type { Bound } from "./bound.ts";
/** The props of `ToggleButton`: those of React Aria's ToggleButton, and the one below. */
export interface ToggleButtonProps extends AriaToggleButtonProps {
    /** The boolean that a button outside a group shows and submits. */
    readonly bound?: Bound;
}
/**
 * The toggle button of blockr.ui: React Aria's ToggleButton
 * (https://react-aria.adobe.com/ToggleButton), drawn with the theme variables,
 * after the ToggleButton of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ToggleButton.tsx).
 * It takes the brand colour where it is picked, and the fill of a hover under
 * the pointer otherwise.
 * Outside a `ToggleButtonGroup`, it has a border of its own.
 * Inside a group, it picks the `id` that it holds.
 *
 * Given `bound`, a button outside a group shows and edits the boolean that
 * its `bound` gives, as blockr.ui's other inputs do.
 * It submits the user's pick at once, and says below itself why its last
 * submit was refused, the `error` of its `bound`.
 */
export declare function ToggleButton({ bound, onChange, ...props }: ToggleButtonProps): ReactElement;
/** The props of `ToggleButtonGroup`: those of React Aria's ToggleButtonGroup, and the ones below. */
export interface ToggleButtonGroupProps extends Omit<AriaToggleButtonGroupProps, "children"> {
    /**
     * The label above the box of the buttons, as blockr.ui's fields take one,
     * which names what the group picks.
     */
    readonly label?: string;
    /** The description below the box of the buttons, as blockr.ui's fields take one. */
    readonly description?: string;
    /** The buttons of the group, each a `ToggleButton` with the `id` that it picks. */
    readonly children?: ReactNode;
    /**
     * The value that the group shows and submits: a string, or an array of
     * strings where its `selectionMode` is "multiple", by the ids of its
     * buttons.
     */
    readonly bound?: Bound;
    /**
     * Whether the buttons may be for older data, as while the request that
     * gives them asks again.
     * A bound group then marks no value that its buttons lack.
     */
    readonly outdated?: boolean;
    /**
     * Whether a bound group of several submits its picks in the order of its
     * buttons, rather than in the order the user picked them.
     */
    readonly ordered?: boolean;
}
/**
 * The toggle button group of blockr.ui: React Aria's ToggleButtonGroup
 * (https://react-aria.adobe.com/ToggleButtonGroup), drawn with the theme
 * variables, after the ToggleButtonGroup of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ToggleButtonGroup.tsx).
 * It draws its buttons side by side in one box, as a field's box, and takes
 * the label and the description of blockr.ui's fields, which a group needs to
 * name what it picks, as a select names it.
 * It holds its buttons, each a `ToggleButton` with the id that it picks.
 *
 * Given `bound`, it shows and edits the string that its `bound` gives, or an
 * array of strings where its `selectionMode` is "multiple", by the ids of its
 * buttons, as blockr.ui's other inputs do.
 * It submits the user's pick at once, a group of several built from the value
 * that the host holds then, through `Bound.get()`, so that it keeps a string
 * that another user added in the meantime.
 * A group of one unsets its value as the user unpicks its pick, unless it
 * sets `disallowEmptySelection`.
 * A group of several submits its picks in the order the user picked them,
 * after those the value holds, or where `ordered`, in the order of its
 * buttons.
 * It draws no button for a value that none of its buttons holds.
 * It marks itself invalid and says below itself which values are not
 * available, as `ComboBox` does, but not while it is `outdated`.
 * The user drops such a value from a group of one by picking a button, and
 * from a group of several by the button that the line holds, Remove, which
 * submits the value without them.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function ToggleButtonGroup({ bound, outdated, ordered, ...props }: ToggleButtonGroupProps): ReactElement;
