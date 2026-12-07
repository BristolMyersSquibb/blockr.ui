import type { Bound, Json } from "../inputs/index.ts";
/**
 * The stub of `Bound`, the interface through which an input of blockr.ui takes
 * the value that it shows and submits
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#testing).
 * It holds a value, records each value that an input commits, types and
 * flushes, and refuses a submit with an error where a test asks it to.
 * So blockr.ui tests its inputs without core, and a package tests a component
 * apart from any host.
 *
 * A test makes the stub with `stubBound()`.
 * A component that the test draws binds an input to it through
 * `useStubBound()`, as a module's UI binds one to a host through core's
 * useValue(), as in `<ComboBox bound={useStubBound(fruit)} label="Fruit" />`.
 * The stub is no `Bound` itself, so that TypeScript refuses an input that takes
 * the stub in place of what the hook gives, which would never draw again.
 *
 * The stub plays a host that takes every submit at once, with no pause:
 *
 * 1. The input calls `Bound.commit()` to submit the value given, and
 *    `Bound.unset()` to submit no value.
 * 2. The input hands the stub what the user typed through `Bound.type()`.
 *    The stub submits nothing, but `Bound.get()` gives what the user typed
 *    from then on.
 * 3. The input calls `Bound.flush()` to submit what the user typed, where the
 *    user typed anything since the last submit.
 * 4. A submit that the stub takes becomes its value, and clears its error.
 *    A submit that it refuses leaves its value, and gives the refusal as its
 *    error.
 * 5. The test's `set()` gives the input another value, as a host announces one.
 *
 * The rules of a binding, such as the pause before what the user typed is
 * submitted, are core's, which core's tests check with core's own stubs.
 */
export interface StubBound {
    /** The value that the stub holds, which it gives the input to show. */
    readonly value: Json | undefined;
    /**
     * Why the stub refused the last submit, which the input shows below itself,
     * or null.
     */
    readonly error: string | null;
    /**
     * Each value that the input committed, in order, and undefined for each
     * `unset()`, whether the stub took it or refused it.
     */
    readonly committed: readonly (Json | undefined)[];
    /** Each value that the input typed, in order. */
    readonly typed: readonly (Json | undefined)[];
    /**
     * Each value that the input submitted with `Bound.flush()`, in order: what
     * the user had typed.
     */
    readonly flushed: readonly (Json | undefined)[];
    /** Gives the input another value, as a host announces one. */
    set(value: Json | undefined): void;
    /**
     * Refuses every submit from now on with the error given, or takes every
     * submit again where given null.
     */
    refuse(error: string | null): void;
}
/**
 * A stub of `Bound` that holds the value given, or none.
 * It takes every submit until the test calls its `refuse()`.
 */
export declare function stubBound(value?: Json): StubBound;
/**
 * The `Bound` through which an input takes the stub's value.
 * A component that a test draws passes it to the input, as a module's UI
 * passes the input what core's useValue() returns.
 * It is an object of its own for each value and error that the stub holds, so
 * that the component draws again as either changes.
 * It throws for a stub that `stubBound()` did not make.
 */
export declare function useStubBound(stub: StubBound): Bound;
