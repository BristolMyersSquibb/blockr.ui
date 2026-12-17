# Test setup

The setup that fails a test on an error or a warning that the test
prints. A package may let some messages pass, as exceptions that it
holds for the moment.

The test prints such a message to the console, through console.error or
console.warn. A package’s vitest.config.ts lists the setup in
`setupFiles`, as `@blockr/ui/stubs/setup`, before its own setup files.
Vitest shows what a passing test prints only on request, so that such a
message would go unseen. The messages include React’s warnings of an
update outside act(): the stubs turn on React’s act environment, in
which React expects each update that a test sets off to run inside
act().

After each test, the setup fails the test where anything printed an
error or a warning while it ran, its hooks included. After the last test
of a file, the setup fails the file where anything printed one outside a
test, as the file loaded or between two tests. Every message still
reaches the console, so that Vitest shows it with the test that fails. A
test names the errors and the warnings that it sets off on purpose with
`expectedErrors()` and `expectedWarnings()` of `@blockr/ui/stubs`, which
take them off the console before the setup sees them. A package that
sets off a message that it cannot fix yet, such as an error that another
package fixes later, holds it as an exception with
[`allowMessage()`](#allowmessage), in a setup file of its own.

The setup loads nothing of React, unlike the stubs. React DOM reads the
hook of React’s developer tools as it loads, and some tests set that
hook first, as core’s tests do to count React’s commits. Those tests can
run with the setup too.

Import it from `@blockr/ui/stubs/setup`.

## allowMessage()

> **allowMessage**(`check`): `void`

Defined in:
[srcts/stubs/setup.ts:78](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/setup.ts#L78)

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
