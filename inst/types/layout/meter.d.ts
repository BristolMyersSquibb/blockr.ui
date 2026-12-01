import type { ReactElement } from "react";
import type { MeterProps as AriaMeterProps, ProgressBarProps as AriaProgressBarProps } from "react-aria-components";
/** The props of `Meter`: those of React Aria's Meter, and the one below. */
export interface MeterProps extends AriaMeterProps {
    /** The label of the meter, which it shows above its bar, after the starter kit's prop of that name. */
    readonly label?: string;
}
/**
 * The meter of blockr.ui, which shows how much of something is taken, such as
 * storage: React Aria's Meter (https://react-aria.adobe.com/Meter), drawn with
 * the theme variables, after the Meter of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Meter.tsx).
 * It takes the props of React Aria's Meter, such as `value` between `minValue`
 * and `maxValue`, 0 and 100 by default.
 * It shows its label and its value, as text, above a bar that fills as far as
 * the value goes.
 * Its bar is green below 70%, orange from 70%, and red from 80%, where its text
 * turns red as well and shows a warning sign.
 */
export declare function Meter({ label, className, ...props }: MeterProps): ReactElement;
/** The props of `ProgressBar`: those of React Aria's ProgressBar, and the one below. */
export interface ProgressBarProps extends AriaProgressBarProps {
    /** The label of the progress bar, which it shows above its bar, after the starter kit's prop of that name. */
    readonly label?: string;
}
/**
 * The progress bar of blockr.ui, which shows how far a task has come: React
 * Aria's ProgressBar (https://react-aria.adobe.com/ProgressBar), drawn with
 * the theme variables, after the ProgressBar of React Aria's Tailwind starter
 * kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ProgressBar.tsx).
 * It takes the props of React Aria's ProgressBar, such as `value` between
 * `minValue` and `maxValue`, 0 and 100 by default.
 * It shows its label and its value, as text, above a bar that fills as far as
 * the value goes, in the brand colour.
 * Where it `isIndeterminate`, as where the task cannot tell, it shows no value,
 * and a part of the bar slides across it, but not while the user prefers
 * reduced motion.
 */
export declare function ProgressBar({ label, className, ...props }: ProgressBarProps): ReactElement;
