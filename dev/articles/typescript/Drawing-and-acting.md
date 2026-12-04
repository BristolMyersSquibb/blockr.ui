# Drawing and acting

What draws a UI in a test, and acts on it, through React’s act().

Import them from `@blockr/ui/stubs`.

## draw()

> **draw**(`node`): `object`

Defined in:
[srcts/stubs/react.ts:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/373fde8fa38795b3d9319e76ec059bd8bc6cbbcd/srcts/stubs/react.ts#L33)

Draws the component in an element of its own on the page, so that its
parts can take the focus, and gives what draws it again with other props
and what unmounts it. It draws through React’s act(), so the component
has drawn once it returns.

### Parameters

| Parameter | Type           |
|-----------|----------------|
| `node`    | `ReactElement` |

### Returns

| Name | Type | Description | Defined in |
|----|----|----|----|
| `el` | `HTMLElement` | The element that holds the component, at the end of the page’s body. | [srcts/stubs/react.ts:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/373fde8fa38795b3d9319e76ec059bd8bc6cbbcd/srcts/stubs/react.ts#L35) |
| `redraw()` | ([`next`](https://rdrr.io/r/base/Control.html)) =\> `void` | Draws the element given in the component’s place, such as the component with other props. | [srcts/stubs/react.ts:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/373fde8fa38795b3d9319e76ec059bd8bc6cbbcd/srcts/stubs/react.ts#L37) |
| `unmount()` | () =\> `void` | Unmounts the component, and takes its element off the page. | [srcts/stubs/react.ts:39](https://github.com/BristolMyersSquibb/blockr.ui/blob/373fde8fa38795b3d9319e76ec059bd8bc6cbbcd/srcts/stubs/react.ts#L39) |

------------------------------------------------------------------------

## step()

> **step**(`fn`): `Promise`\<`void`\>

Defined in:
[srcts/stubs/react.ts:20](https://github.com/BristolMyersSquibb/blockr.ui/blob/373fde8fa38795b3d9319e76ec059bd8bc6cbbcd/srcts/stubs/react.ts#L20)

Does what the test does to the page or to a component’s `bound`, and
then what React scheduled in turn, through React’s act(). It resolves
once React has run what it scheduled, so that the test reads the page as
the user would see it. Loading the stubs turns on React’s act
environment, so React warns of an update that a test sets off outside
[`step()`](https://rdrr.io/r/stats/step.html) and [`draw()`](#draw).

### Parameters

| Parameter | Type          |
|-----------|---------------|
| `fn`      | () =\> `void` |

### Returns

`Promise`\<`void`\>
