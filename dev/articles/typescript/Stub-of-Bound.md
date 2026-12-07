# Stub of Bound

The stub of
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound),
which stands in for a host in the test of an input.

Import them from `@blockr/ui/stubs`.

## stubBound()

> **stubBound**(`value?`): [`StubBound`](#stubbound-2)

Defined in:
[srcts/stubs/bound.ts:84](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L84)

A stub of
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)
that holds the value given, or none. It takes every submit until the
test calls its `refuse()`.

### Parameters

| Parameter | Type |
|----|----|
| `value?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#json) |

### Returns

[`StubBound`](#stubbound-2)

------------------------------------------------------------------------

## useStubBound()

> **useStubBound**(`stub`):
> [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)

Defined in:
[srcts/stubs/bound.ts:166](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L166)

The
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)
through which an input takes the stub’s value. A component that a test
draws passes it to the input, as a module’s UI passes the input what
core’s useValue() returns. It is an object of its own for each value and
error that the stub holds, so that the component draws again as either
changes. It throws for a stub that [`stubBound()`](#stubbound) did not
make.

### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `stub`    | [`StubBound`](#stubbound-2) |

### Returns

[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)

------------------------------------------------------------------------

## StubBound

Defined in:
[srcts/stubs/bound.ts:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L40)

The stub of
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound),
the interface through which an input of blockr.ui takes the value that
it shows and submits
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#testing>).
It holds a value, records each value that an input commits, types and
flushes, and refuses a submit with an error where a test asks it to. So
blockr.ui tests its inputs without core, and a package tests a component
apart from any host.

A test makes the stub with [`stubBound()`](#stubbound). A component that
the test draws binds an input to it through
[`useStubBound()`](#usestubbound), as a module’s UI binds one to a host
through core’s useValue(), as in
`<ComboBox bound={useStubBound(fruit)} label="Fruit" />`. The stub is no
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)
itself, so that TypeScript refuses an input that takes the stub in place
of what the hook gives, which would never draw again.

The stub plays a host that takes every submit at once, with no pause:

1.  The input calls
    [`Bound.commit()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundcommit)
    to submit the value given, and
    [`Bound.unset()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundunset)
    to submit no value.
2.  The input hands the stub what the user typed through
    [`Bound.type()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundtype).
    The stub submits nothing, but
    [`Bound.get()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundget)
    gives what the user typed from then on.
3.  The input calls
    [`Bound.flush()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundflush)
    to submit what the user typed, where the user typed anything since
    the last submit.
4.  A submit that the stub takes becomes its value, and clears its
    error. A submit that it refuses leaves its value, and gives the
    refusal as its error.
5.  The test’s [`set()`](#stubboundset) gives the input another value,
    as a host announces one.

The rules of a binding, such as the pause before what the user typed is
submitted, are core’s, which core’s tests check with core’s own stubs.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `value` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#json) \| `undefined` | The value that the stub holds, which it gives the input to show. | [srcts/stubs/bound.ts:42](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L42) |
|  `error` | `readonly` | `string` \| `null` | Why the stub refused the last submit, which the input shows below itself, or null. | [srcts/stubs/bound.ts:47](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L47) |
|  `committed` | `readonly` | readonly ([`Json`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#json) \| `undefined`)\[\] | Each value that the input committed, in order, and undefined for each `unset()`, whether the stub took it or refused it. | [srcts/stubs/bound.ts:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L52) |
|  `typed` | `readonly` | readonly ([`Json`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#json) \| `undefined`)\[\] | Each value that the input typed, in order. | [srcts/stubs/bound.ts:54](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L54) |
|  `flushed` | `readonly` | readonly ([`Json`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#json) \| `undefined`)\[\] | Each value that the input submitted with [`Bound.flush()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundflush), in order: what the user had typed. | [srcts/stubs/bound.ts:59](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L59) |

### Methods

#### set()

> **set**(`value`): `void`

Defined in:
[srcts/stubs/bound.ts:61](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L61)

Gives the input another value, as a host announces one.

##### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#json) \| `undefined` |

##### Returns

`void`

#### refuse()

> **refuse**(`error`): `void`

Defined in:
[srcts/stubs/bound.ts:66](https://github.com/BristolMyersSquibb/blockr.ui/blob/dc714eab8c6247e053a6536287062094c9b4e170/srcts/stubs/bound.ts#L66)

Refuses every submit from now on with the error given, or takes every
submit again where given null.

##### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `error`   | `string` \| `null` |

##### Returns

`void`
