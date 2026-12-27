# Design

**Layered Haskell** is a _layered_ functional language in which users can enable and disable various language features at will. 
The modularity of Layered Haskell enables language variants that support a gentle introduction to functional programming for novices while also providing a means for exploring language extensions.

The lexer for the language is monolithic (that is, there is only one `Lexer.x` file), and is implemented in Alex (`.x`). The parser(s) for the language are modular (that is, there are several `Parser.y` files), and they are implemented in Happy (`.y`).

> **Requirements:** [REQUIREMENTS.md](./REQUIREMENTS.md)

## Architecture

Whenever the set of enabled features changes, the `LayeredHaskell` executable is rebuilt. Each time the executable is rebuilt, an executable named `LayeredHaskell-make` is invoked. `LayeredHaskell-make` merges Haskell and Happy program fragments to generate source files for a language variant. An input file is then parsed, typechecked, and interpreted using the updated `LayeredHaskell` executable. This flow is illustrated at a high level in the following diagram.

![The architecture of Layered Haskell](./LayeredHaskellArchitecture.png)

`LayeredHaskell-make` defines feature dependencies (what features are needed to enable this feature?) and implications (is this feature automatically enabled when other features are enabled?) via the `resolve` function, which reads from an internal registry containing every feature. These are summarized in the following.

|Feature|Name|...depends on...|...is implied by...|
|---|---|---|---|
|Expressions|E*|_none_|_none_|
|Basic types (`Int` and `Bool`)|B|E|_none_|
|(Monomorphic) algebraic datatypes|D|E|_none_|
|Functions and patterns|F|B or D|_none_|
|Case expressions|C*|_none_|F and D|
|List and tuple syntax|L|F and D|_none_|
|Infix operators|X*|_none_|B or F|
|(Prenex) polymorphism|P|D|_none_|

Features marked with an asterisk (*) are _hidden_. These features cannot be enabled manually, since doing so might produce partial or ill-typed source files.

## Interface

Layered Haskell will include a REPL (read-eval-print loop), providing an interactive environment in which students can load files and evaluate arbitrary expressions. 

> [!NOTE]
> The REPL for Layered Haskell will have essentially the same interface as the REPL provided by GHC (the Glasgow Haskell Compiler).

## Inputs and outputs

Input programs are effectively given as strings. (More accurately, [Text](https://hackage-content.haskell.org/package/text-2.1.5) values for the sake of efficiency.)

The aforementioned REPL will be able to load files or read directly from user input. Layered Haskell's parser(s) are well-equipped to handle either kind of input.

The anticipated interpreter will output values, which are then pretty-printed in the REPL. While the notion of "value" differs across features, we generally define values as expressions that cannot be evaluated any further. For instance, B defines plain integers and Booleans as values.

## Deployment

This project will be deployed via a number of executables for each predefined layer, and be distributed via a GitHub Release. There will be three executables for each layer, which should be compatible with reasonably recent versions of Windows, macOS, and Linux, respectively. We have defined a [build script](../scripts/Build.hs) that automates this process. 

The set of enabled features cannot be changed through the executables.
This is a restriction we reasonably impose on students, as they should have no need to manage features at such a granular level.

## Open questions

- What should error messages look like? They should support students while also avoiding an unnecessarily complicated implementation. This leads to the question: how should error messages be represented? A plain string does not seem sufficient for this task.
- How should the interpreter and typechecker be implemented across features?

## Deferred questions

- Should (or _can_) type inference be its own feature?
- Should (or _can_) strict and lazy evaluation be their own features?

> [!NOTE]
> Layered Haskell will use eager evaluation by default. This diverges from Haskell, which uses lazy evaluation.