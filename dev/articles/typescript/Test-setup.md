# Test setup

The setup that fails a test on an error or a warning that it prints, and
the exceptions that a package holds.

Import it from `@blockr/ui/stubs/setup`.

## allowMessage()

> **allowMessage**(`check`): `void`

Defined in:
[srcts/stubs/setup.ts:74](https://github.com/BristolMyersSquibb/blockr.ui/blob/0c74167fe3aa4c4b131461f200b52c20efe92267/srcts/stubs/setup.ts#L74)

Lets every message that the check accepts pass, in every test from here
on, as an exception that a package holds for the moment. The check reads
the message as the console prints it, with the values of placeholders
such as %s filled in. It runs as the message is printed, so that it can
read where the message came from in the stack that new Error() gives.

### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `check`   | (`message`) =\> `boolean` |

### Returns

`void`
