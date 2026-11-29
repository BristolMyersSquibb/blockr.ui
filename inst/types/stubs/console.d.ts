/**
 * Takes off the console the errors that a test sets off on purpose: those
 * whose messages match one of the patterns, for the rest of the test.
 * It gives the messages that it took, in order, which the test counts.
 * A pattern reads the message as the console prints it, with the values of
 * placeholders such as %s filled in, as in React's messages.
 * Any other error reaches the console, and the setup of
 * `@blockr/ui/stubs/setup` fails the test on it.
 */
export declare function expectedErrors(...patterns: readonly RegExp[]): string[];
/**
 * Takes off the console the warnings that a test sets off on purpose, as
 * `expectedErrors()` takes the errors.
 */
export declare function expectedWarnings(...patterns: readonly RegExp[]): string[];
