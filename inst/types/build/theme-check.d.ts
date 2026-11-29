export interface Checked {
    name: string;
    text: string;
}
export interface Problem {
    file: string;
    line: number;
    message: string;
}
export declare function themeProblems(stylesheets: readonly Checked[], code: readonly Checked[], own: boolean): Problem[];
export declare function themeError(problems: readonly Problem[]): Error;
/**
 * Fails a package's build where its stylesheets or its code fail one of the checks of the Tailwind half of the build preset
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 * It takes the paths of the stylesheets that the build wrote, as `stylesheets`, and of its code, as `code`:
 * the files in which the package names classes, such as the files that Tailwind CSS scanned for classes.
 * It rejects with an error, which names the file of each problem by its path as given, and the line, where:
 *
 * 1. A stylesheet reads a variable of blockr.ui's, under `--bk-`, that the list of theme variables, `themeVariables`, lacks,
 *    in plain CSS or in an arbitrary value, such as `bc:bg-[var(--bk-color-blue)]`.
 *    Only the variables of the list are what blockr.ui's stylesheet provides other packages
 *    (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-list-of-theme-variables).
 * 2. A stylesheet carries the comment in which Tailwind writes its version, with another version than blockr.ui pins.
 *    The properties that Tailwind registers for its utilities, such as `--tw-blur`, carry no prefix,
 *    so stylesheets that two versions of Tailwind wrote could register them differently.
 *    Plain CSS carries no such comment and passes.
 * 3. The package's stylesheet sets a variable under `--bk-`, as `--bk-color-card: #fff`,
 *    in plain CSS or through an arbitrary property, such as `bc:[--bk-radius:0]`.
 *    Only blockr.ui's stylesheet sets them, with their defaults.
 *    A frontend gives its values in a theme, which its method of frontend_theme() returns in R,
 *    and R writes that theme into the page's head
 *    (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#where-the-values-are-set).
 *    A value in a stylesheet would escape the frontend's tests of the defaults that it keeps,
 *    and a value on an element below `:root` would win there over the themes of the frontend and of the app.
 * 4. The code names a class of a colour of Tailwind's palette, such as `bc:bg-blue-600`,
 *    or of a step of the faces, the sizes of text, the radii or the shadows that the theme variables lack, such as
 *    `bc:shadow-2xl`, under any prefix.
 *    The preset drops them, and Tailwind skips a class that it does not know without a word,
 *    so such a class writes nothing (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#colours).
 * 5. The package's code names a class under `bk:`, which blockr.ui alone writes, for its own components.
 *    So those classes come and go with blockr.ui's components
 *    (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#prefixes).
 *
 * A package that runs no Tailwind, as the dock writes plain CSS, runs the check on its CSS and on its code.
 */
export declare function themeCheck(files: {
    stylesheets?: readonly string[];
    code?: readonly string[];
}): Promise<void>;
