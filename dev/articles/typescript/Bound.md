# Bound

The interface through which an input takes the value that it shows and
submits, and the values that it takes.

Import them from `@blockr/ui`.

## Bound

Defined in:
[srcts/inputs/bound.ts:41](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L41)

The interface through which an input of blockr.ui takes the value that
it shows and submits, its prop `bound`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-interface-bound>).
Core’s `useValue()` returns one, which binds a block’s state arg or a
board option’s value, and a test makes one with `stubBound()` of
`@blockr/ui/stubs`. The interface names no host, no block and no board
option, so the inputs hold nothing of core’s. An input without a `bound`
takes React Aria’s value props instead.

What implements it for a host keeps the contract’s rules, as core’s
binding does
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract>):

1.  The binding holds a value of the host’s, and gives it to the input
    as [`value`](#property-boundvalue).
2.  The input calls [`commit()`](#boundcommit) as the user picks,
    [`type()`](#boundtype) as the user types, and
    [`flush()`](#boundflush) as the user presses Enter or leaves the
    input.
3.  The binding waits for the user’s pause before it submits what the
    user typed.
4.  While the user types, the binding gives the input no value that the
    host announces.
5.  Where the host refuses a submit, the binding gives the input why, as
    [`error`](#property-bounderror), and the input shows it below
    itself.

So every input keeps the rules alike, whoever implements `Bound` for a
host. The interface leaves out the release() of core’s binding, which
core’s hook calls as the input unmounts, so that an input never ends a
binding that its caller made.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `value` | `readonly` | [`Json`](#json) \| `undefined` | The value that the binding last gave the input to show. | [srcts/inputs/bound.ts:43](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L43) |
|  `error` | `readonly` | `string` \| `null` | Why the last submit was refused, which the input shows below itself. | [srcts/inputs/bound.ts:45](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L45) |

### Methods

#### get()

> **get**(): [`Json`](#json) \| `undefined`

Defined in:
[srcts/inputs/bound.ts:47](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L47)

The value as it is held now.

##### Returns

[`Json`](#json) \| `undefined`

#### commit()

> **commit**(`value`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/inputs/bound.ts:49](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L49)

Submits a pick at once, and resolves with whether it was taken.

##### Parameters

| Parameter | Type            |
|-----------|-----------------|
| `value`   | [`Json`](#json) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

#### unset()

> **unset**():
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/inputs/bound.ts:51](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L51)

Clears the value, as for an arg without a default.

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

#### type()

> **type**(`value`): `void`

Defined in:
[srcts/inputs/bound.ts:53](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L53)

Takes what the user typed, which is submitted once the user pauses.

##### Parameters

| Parameter | Type                           |
|-----------|--------------------------------|
| `value`   | [`Json`](#json) \| `undefined` |

##### Returns

`void`

#### flush()

> **flush**(): `void`

Defined in:
[srcts/inputs/bound.ts:58](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L58)

Submits what the user typed at once, as on Enter or as the user leaves
the input.

##### Returns

`void`

------------------------------------------------------------------------

## Json

> **Json** = `null` \| `boolean` \| `number` \| `string` \| readonly
> [`Json`](#json)\[\] \| {\[`key`: `string`\]: [`Json`](#json); }

Defined in:
[srcts/inputs/bound.ts:9](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/bound.ts#L9)

The plain JSON values that an input shows and submits. They are
read-only, so that no input changes a value that its `bound` holds in
place.
