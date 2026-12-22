_This changelog only relates to the `raffia` crate._

## v0.15.0

- **Breaking**: Removed `variant_helpers` feature. Please just use Rust pattern matching or `matches!` macro.
- **Breaking**: Removed `PartialEq` impls of AST types. Please use `.span_ignored_eq()` instead.
- **Breaking**: `comments` and `ignore_comments` methods are removed from `ParserBuilder`. No need to pass a `Vec` for collecting comments. Instead, just call `.comments()` methods on `Parser` after parsing.
- **Breaking**: MSRV is 1.100.
- Added support of Rust 1.100 stabilized `Allocator` trait. Custom allocator can be specified with `ParserBuilder::new_in()`.

## v0.14.2

- Fixed TailwindCSS `@apply` at-rule.
- Fixed CSS `@apply` at-rule in SCSS/Sass.

## v0.14.1

- Added open and close paren spans of `FunctionSignature` node.

## v0.14.0

- Fixed infinite loop on EOF inside bracket block.
- Added support of `anchored()` container queries.
- Stop exponential backtracking on unclosed nested functions.
- Added support of IE-specific declaration syntax.
- Added support of `@view-transition` at-rule.
- Added support of CSS `type()` function.
- Added support of CSS `@function` at-rule.
- Added support of CSS `@private` at-rule.
- Added support of CSS `@mixin`, `@apply`, `@contents` at-rule.

## v0.13.0

- Treat some invalid component values and tokens as recoverable errors.
- Fixed parsing Less negative value.
- Fixed parsing Less binary operation without whitespaces.
- Fixed handling plus token in Less.

## v0.12.3

- Fixed recognizing anonymous `scroll-state` container queries.
- Fixed termination of Sass list without parens.

## v0.12.2

- Fixed span of `SimpleBlock` in Sass.

## v0.12.1

- Fixed unwanted token in maps in Sass.

## v0.12.0

- Added support of TailwindCSS `--color-*` like namespace syntax.
- Fixed Sass indentation bug.

## v0.11.2

- Fixed mistake of handling whitespace token in Sass.
- Fixed unwanted token in functions in Sass.

## v0.11.1

- Fixed leading empty lines in Sass.

## v0.11.0

- Moved some derives behind feature flags.

## v0.10.0

- Added support of `scroll-state` in `@container` at-rule.

## v0.9.2

- Allow missing semicolon for last unknown at-rule.

## v0.9.1

- Fixed parsing top-level declarations without trailing whitespaces.

## v0.9.0

- Changed: treat top level declarations as recoverable errors.
- Added support of non-standard Tailwind CSS `@media screen()` syntax.

## v0.8.2

- Removed special logic of parsing IE-specific `alpha` function, making its arguments more accessible.

## v0.8.1

- Fixed `serde` crate was introduced unexpectedly if `serialize` feature is disabled.

## v0.8.0

- Added paren spans of pseudo class selector.
- Added paren spans of pseudo element selector.
- Added support of `@position-try` at-rule.

## v0.7.4

- Fixed span when parsing Sass flags.

## v0.7.3

- Fixed leading combinator in nested qualified rule.

## v0.7.2

- Fixed Sass arbitrary argument following a number which ends with `.`.

## v0.7.1

- Fixed parsing `@layer` at-rule.

## v0.7.0

- Allowed comments in compound selector.
- Fixed stripping UTF-8 BOM when creating parser with `ParserBuilder`.
- Fixed possible infinite loop when parsing pseudo selector arguments.
- Fixed line break in Sass interpolated URL.
- Fixed line comments in Sass (indented syntax).
- Added support of `@custom-selector` at-rule.

## v0.6.0

- Allowed parsing custom property value as normal declaration value.
- Added support of `@scope` at-rule.
- Fixed parsing `@namespace` at-rule.
- Fixed span of Sass `@if` at-rule.
- Added UTF-8 BOM support.
- Changed some AST types with `Box` as wrapper.
- Added token spans for some AST nodes.
- Allowed comments after `:` or `::` in pseudo selectors.
- Allowed comments in type selector.
- Allowed comments in attribute selector name.
- Fixed custom properties in some cases.
- Fixed unknown at-rule prelude.
- Added support for enabling an option to tolerate semicolons in Sass.
- Fixed media query comparison in Sass.
- Fixed parsing nested Sass unary expression.
- Fixed parsing Sass arbitrary argument with comments or whitespaces.
- Allowed tokens in function call.

## v0.5.1

- Rejected whitespace or comments in Sass arbitrary argument.
- Added token spans for some AST nodes.

## v0.5.0

- Changed AST of `@supports` at-rule.
- Changed AST of Sass list.
- Changed AST of most of Sass at-rules.

## v0.4.0

- Added support of `@starting-style` at-rule.
- Changed structure of comments.
- Changed AST of dimension.
- Fixed span when there's a trailing comma in `SelectorList`.
- Changed `Syntax` enum ser/de-able only when `config_serde` enabled.
- Added support of Less.

## v0.3.0

- Reject unexpected `@else` at-rule in Sass.
- Added Sass `@at-root` at-rule support.
- Added CSS `An+B of S` syntax support.
- Fixed parsing selector with Less interpolation.
- Added Sass keyword arguments and arbitrary argument support in functions.
- Added Sass-interpolated function name support.
- Added `!global` flag support in Sass variable declaration.
- Added empty arguments support in Sass `@content` at-rule.
- Fixed ambiguous nested rules.
- Fixed parsing comments with `*` char.
- Fixed incorrect Sass nesting declaration parsing.
- Fixed checking invalid ID selector.
- Reject `!default` flag in Sass `@use` at-rule.
- Added qualified rule begins with combinator support in Sass.
- Fixed parsing Sass placeholder selector with interpolation.
- Fixed parsing selector with Sass interpolation.
- Added `!important` in Sass functions support.
- Fixed single hyphen in Sass interpolation.
- Fixed Sass interpolation in custom properties.
- Fixed Sass interpolation in `:nth-*` selector.
- Changed Sass function call AST.
- Fixed parsing Sass `@include` with module name.
- Added support of Sass list without parens.
- Added support of Sass variable declaration with namespace.
- Added support of Sass interpolation in at-rule name.
- Added support of Sass arbitrary argument in CSS math functions.
- Fixed Sass expression in media query.
- Added support of Sass deprecated `@elseif` syntax.
- Fixed parsing Sass `@include` and `@content` arguments.
- Fixed parsing Sass `@mixin` parameters.
- Fixed parsing Sass `@extend` at-rule.
- Fixed trailing comma in selector in Sass.
- Fixed parsing Sass list in `@each` at-rule.
- Added support of IE `filter` property.
- Fixed parsing Sass interpolation with trailing non-name start.
- Fixed parsing Sass binary plus/minus expression.
- Changed Sass interpolation AST.
- Added support of Sass variable as media feature in `@media` at-rule.
- Fixed some edge cases of `url()`.
- Added support of treating `url()` as function in Sass.
- Added support of single combinator only at selector in Sass.
- Try parsing unknown at-rule prelude as component value.
- Added support of non-standard `:global` pseudo class selector.
- Changed AST of expression in Sass `@return`, `@debug`, `@warn`, `@error` at-rule and module config.
- Added partial support of Sass division.
- Added support of allowing keyframe block in Sass `@mixin` and `@include` at-rule.
- Added support of allowing Sass at-rule in `@keyframes` at-rule.
- Fixed delimiter being calculated in Sass binary expression.
- Added support of deprecated Sass `@import` syntax.
- Fixed Sass statements in `@keyframes` at-rule.
- Changed AST of nesting selector.
- Reject duplicated Sass flag in variable declaration.
- Added support of Less property variable.
- Added support of Less escaped string.
- Added support of Less JavaScript code snippet.

## v0.2.0

- Added impl `Copy` trait for `Syntax`.
- Added `revert` and `revert-layer` to CSS-wide keywords.
- Fixed parsing Sass `@extend` at-rule.
- Fixed parsing Sass `@forward` at-rule.
- Fixed parsing CSS `@supports` at-rule with function.

## v0.1.0

- Initial release.
