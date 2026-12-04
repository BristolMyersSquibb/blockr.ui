// The tags of blockr.ui: React Aria's TagGroup, TagList and Tag, drawn with
// the theme variables as the chips of the ComboBox's field.

import { createContext, useContext } from "react";
import type { ReactElement, ReactNode } from "react";
import { Button, composeRenderProps, Tag as AriaTag, TagGroup as AriaTagGroup, TagList, Text } from "react-aria-components";
import type { TagGroupProps as AriaTagGroupProps, TagListProps, TagProps as AriaTagProps } from "react-aria-components";
import { styles } from "../styles/index.ts";
import { Icon } from "../icon/index.ts";
import { X } from "../vendor/index.ts";
import { Description, Label } from "./inputs.tsx";

// The colours of a tag: a quiet fill with the edge of an outline, "gray", or
// with an edge in the brand colour, "accent".
const colors = {
  gray: "bk:border-border bk:bg-muted",
  accent: "bk:border-primary bk:bg-muted",
} as const;

type Color = keyof typeof colors;

const ColorContext = createContext<Color>("gray");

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
export function TagGroup<T extends object>({
  label,
  description,
  errorMessage,
  items,
  children,
  renderEmptyState,
  color = "gray",
  className,
  ...props
}: TagGroupProps<T>): ReactElement {
  return (
    <AriaTagGroup {...props} className={`${styles.field} ${className ?? ""}`}>
      {label === undefined ? null : <Label>{label}</Label>}
      <ColorContext.Provider value={color}>
        <TagList items={items} renderEmptyState={renderEmptyState} className="bk:flex bk:min-w-0 bk:flex-wrap bk:gap-1">
          {children}
        </TagList>
      </ColorContext.Provider>
      {description === undefined ? null : <Description>{description}</Description>}
      {errorMessage === undefined ? null : (
        <Text slot="errorMessage" className={styles.alert}>
          {errorMessage}
        </Text>
      )}
    </AriaTagGroup>
  );
}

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
export function Tag({ children, color, className, ...props }: TagProps): ReactElement {
  const textValue = typeof children === "string" ? children : undefined;
  const groupColor = useContext(ColorContext);
  return (
    <AriaTag
      textValue={textValue}
      {...props}
      className={composeRenderProps(className, (given) => `${TAG} ${colors[color ?? groupColor]} ${given ?? ""}`)}
    >
      {composeRenderProps(children, (children, { allowsRemoving }) => (
        <>
          <span className="bk:truncate">{children}</span>
          {allowsRemoving ? (
            <Button slot="remove" className={REMOVE}>
              <Icon icon={X} size={10} />
            </Button>
          ) : null}
        </>
      ))}
    </AriaTag>
  );
}

// The classes of a tag and of its button, as of a chip of the ComboBox's
// field.
const TAG =
  "bk:inline-flex bk:max-w-full bk:min-w-0 bk:cursor-default bk:items-center bk:gap-0.5 bk:rounded-sm bk:border bk:px-1.5 bk:py-0 bk:font-sans bk:text-xs bk:leading-5 bk:outline-none bk:data-allows-removing:pr-0.5 bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-selected:border-primary bk:data-selected:bg-primary bk:data-selected:text-primary-foreground bk:data-disabled:opacity-50";
const REMOVE =
  "bk:flex bk:size-4 bk:shrink-0 bk:cursor-pointer bk:items-center bk:justify-center bk:rounded-sm bk:border-0 bk:bg-transparent bk:p-0 bk:text-inherit bk:data-hovered:bg-accent bk:data-hovered:text-accent-foreground";
