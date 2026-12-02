# Expected messages

The helpers with which a test takes the errors and the warnings that it
sets off on purpose off the console.

Import them from `@blockr/ui/stubs`.

## expectedErrors()

> **expectedErrors**(…`patterns`): `string`\[\]

Defined in:
[srcts/stubs/console.ts:16](https://github.com/BristolMyersSquibb/blockr.ui/blob/0c74167fe3aa4c4b131461f200b52c20efe92267/srcts/stubs/console.ts#L16)

Takes off the console the errors that a test sets off on purpose: those
whose messages match one of the patterns, for the rest of the test. It
gives the messages that it took, in order, which the test counts. A
pattern reads the message as the console prints it, with the values of
placeholders such as %s filled in, as in React’s messages. Any other
error reaches the console, and the setup of `@blockr/ui/stubs/setup`
fails the test on it.

### Parameters

| Parameter   | Type                  |
|-------------|-----------------------|
| …`patterns` | readonly `RegExp`\[\] |

### Returns

`string`\[\]

------------------------------------------------------------------------

## expectedWarnings()

> **expectedWarnings**(…`patterns`): `string`\[\]

Defined in:
[srcts/stubs/console.ts:24](https://github.com/BristolMyersSquibb/blockr.ui/blob/0c74167fe3aa4c4b131461f200b52c20efe92267/srcts/stubs/console.ts#L24)

Takes off the console the warnings that a test sets off on purpose, as
[`expectedErrors()`](#expectederrors) takes the errors.

### Parameters

| Parameter   | Type                  |
|-------------|-----------------------|
| …`patterns` | readonly `RegExp`\[\] |

### Returns

`string`\[\]
