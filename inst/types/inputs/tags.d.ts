import type { ReactElement, ReactNode } from "react";
import type { TagGroupProps as AriaTagGroupProps, TagListProps, TagProps as AriaTagProps } from "react-aria-components";
declare const colors: {
    readonly gray: "bk:border-border bk:bg-muted";
    readonly accent: "bk:border-primary bk:bg-muted";
};
type Color = keyof typeof colors;
/**
 * The props of `TagGroup`: those of React Aria's TagGroup, the `items`, the
 * `children` and the `renderEmptyState` of its TagList, and the ones below.
 */
export interface TagGroupProps<T> extends Omit<AriaTagGroupProps, "children">, Pick<TagListProps<T>, "items" | "children" | "renderEmptyState"> {
    /**
     * The colour of the group's tags, unless a tag gives its own, which the
     * starter kit adds: "gray", a quiet fill with the edge of an outline, by
     * default, or "accent", with an edge in the brand colour.
     */
    readonly color?: Color;
    /** The label above the tags, which the starter kit adds. */
    readonly label?: string;
    /** The description below the tags, which the starter kit adds. */
    readonly description?: string;
    /** The error that the group shows below its tags, where it is given, which the starter kit adds. */
    readonly errorMessage?: string;
}
/**
 * The tag group of blockr.ui: React Aria's TagGroup and TagList
 * (https://react-aria.adobe.com/TagGroup), drawn with the theme variables,
 * after the TagGroup of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TagGroup.tsx),
 * as the chips of the field of `ComboBox`.
 * It holds its tags, each a `Tag` with its text as its children.
 * The user picks a tag where the group's `selectionMode` picks, and removes
 * one by its button where the group takes `onRemove`.
 * The tags wrap onto more lines.
 * A tag group takes no `bound`: a caller that picks or removes with it holds
 * what it picks itself.
 */
export declare function TagGroup<T extends object>({ label, description, errorMessage, items, children, renderEmptyState, color, className, ...props }: TagGroupProps<T>): ReactElement;
/** The props of `Tag`: those of React Aria's Tag, and the ones below. */
export interface TagProps extends AriaTagProps {
    /** The colour of the tag, which the starter kit adds: the colour of its group unless given. */
    readonly color?: Color;
    /** The text of the tag, which React Aria takes as its `textValue` where it is a string. */
    readonly children?: ReactNode;
}
/**
 * A tag of a `TagGroup`, drawn as a chip of the field of `ComboBox`.
 * It shows its text, and the button that removes it where its group takes
 * `onRemove`.
 * It cuts its text off where the tag is too narrow for it.
 * A picked tag takes the brand colour.
 */
export declare function Tag({ children, color, className, ...props }: TagProps): ReactElement;
export {};
