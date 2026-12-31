# Lask Language Specification

This document is the language specification of Lask that satisfies the requirements definition document (`requirements.md`). This specification is intended to serve as the reference for implementation, verification, and editor integration.


## Table of Contents

- [Lask Language Specification](#lask-language-specification)
  - [Table of Contents](#table-of-contents)
  - [1. Introduction](#1-introduction)
    - [1.1 Purpose](#11-purpose)
    - [1.2 Intended Audience](#12-intended-audience)
    - [1.3 Scope of the Specification](#13-scope-of-the-specification)
    - [1.4 Out of Scope](#14-out-of-scope)
    - [1.5 Relationship to the Requirements Definition Document](#15-relationship-to-the-requirements-definition-document)
    - [1.6 Terminology](#16-terminology)
  - [2. Notation](#2-notation)
  - [3. Lexical Specification](#3-lexical-specification)
    - [3.1 Comments](#31-comments)
    - [3.2 Identifiers](#32-identifiers)
    - [3.3 Literals and Environment Tokens](#33-literals-and-environment-tokens)
  - [4. Type System](#4-type-system)
    - [4.1 Classification of Types](#41-classification-of-types)
    - [4.2 Type Syntax](#42-type-syntax)
    - [4.3 Type Annotations and Inference](#43-type-annotations-and-inference)
    - [4.4 Type Semantics](#44-type-semantics)
    - [4.5 Serializable and Non-serializable Types](#45-serializable-and-non-serializable-types)
    - [4.6 Classes and Instances](#46-classes-and-instances)
    - [4.7 Refinement Types](#47-refinement-types)
  - [5. Declarations and Modules](#5-declarations-and-modules)
  - [6. Expressions](#6-expressions)
    - [6.1 Function Parameters, Lambda Expressions, and Higher-Order Functions](#61-function-parameters-lambda-expressions-and-higher-order-functions)
    - [6.2 Operators](#62-operators)
    - [6.3 Asynchronous Invocation and Awaiting](#63-asynchronous-invocation-and-awaiting)
    - [6.4 Control Structures](#64-control-structures)
    - [6.5 Procedural Notation](#65-procedural-notation)
    - [6.6 Command Execution Expressions](#66-command-execution-expressions)
    - [6.7 Environment Expressions](#67-environment-expressions)
    - [6.8 Accessor Expressions](#68-accessor-expressions)
    - [6.9 Error Handling Expressions](#69-error-handling-expressions)
    - [6.10 Secret Bindings](#610-secret-bindings)
  - [7. Static Semantics](#7-static-semantics)
    - [7.1 Verification Context](#71-verification-context)
    - [7.2 Name Resolution Order](#72-name-resolution-order)
    - [7.3 Scope and Shadowing](#73-scope-and-shadowing)
    - [7.4 Integration of Type Annotations and Inference](#74-integration-of-type-annotations-and-inference)
    - [7.5 Call Consistency](#75-call-consistency)
    - [7.6 Static Expansion Order of Syntactic Sugar](#76-static-expansion-order-of-syntactic-sugar)
    - [7.7 Static Errors](#77-static-errors)
  - [8. Dynamic Semantics](#8-dynamic-semantics)
    - [8.1 Evaluation Relation](#81-evaluation-relation)
    - [8.2 Values and Closures](#82-values-and-closures)
    - [8.3 Function Application](#83-function-application)
    - [8.4 Sequential Execution of `do`](#84-sequential-execution-of-do)
    - [8.5 Control Structures (Core Functions)](#85-control-structures-core-functions)
    - [8.6 Asynchrony (Core Functions)](#86-asynchrony-core-functions)
    - [8.7 Command Execution (Core Function)](#87-command-execution-core-function)
    - [8.8 Evaluation of Environment Expressions (Core Expression)](#88-evaluation-of-environment-expressions-core-expression)
    - [8.9 Evaluation of Accessor Expressions (Core Expression)](#89-evaluation-of-accessor-expressions-core-expression)
    - [8.10 Failure Propagation and Recovery](#810-failure-propagation-and-recovery)
  - [9. Standard I/O and Data Flow](#9-standard-io-and-data-flow)
    - [9.1 I/O Channel Model](#91-io-channel-model)
    - [9.2 Ingestion of Standard Input](#92-ingestion-of-standard-input)
    - [9.3 Standard Input Reference Variable](#93-standard-input-reference-variable)
    - [9.4 Standard Input Decoding](#94-standard-input-decoding)
    - [9.5 Role of Standard Output](#95-role-of-standard-output)
    - [9.6 Role of Standard Error](#96-role-of-standard-error)
    - [9.7 Inter-Function Data Flow and Pipes](#97-inter-function-data-flow-and-pipes)
    - [9.8 Secret References](#98-secret-references)
  - [10. Execution Environments](#10-execution-environments)
    - [10.1 The `Environment` Type and Environment Expressions](#101-the-environment-type-and-environment-expressions)
    - [10.2 Target Environment Profiles and Their Options](#102-target-environment-profiles-and-their-options)
    - [10.3 Container Image Resolution and Materialization](#103-container-image-resolution-and-materialization)
    - [10.4 Environment Resolution Rules](#104-environment-resolution-rules)
    - [10.5 Working Directory Rules](#105-working-directory-rules)
    - [10.6 Environment Variable Rules](#106-environment-variable-rules)
    - [10.7 Permission Boundary](#107-permission-boundary)
    - [10.8 Responsibilities for Absorbing Environment Differences](#108-responsibilities-for-absorbing-environment-differences)
    - [10.9 Command Dispatch](#109-command-dispatch)
    - [10.10 Container Engine](#1010-container-engine)
    - [10.11 Access Constraints](#1011-access-constraints)
    - [10.12 Egress](#1012-egress)
  - [11. CLI Specification](#11-cli-specification)
    - [11.1 Subcommands](#111-subcommands)
    - [11.2 Function Invocation](#112-function-invocation)
    - [11.3 Input/Output Contract](#113-inputoutput-contract)
    - [11.4 Environment List (`envs`)](#114-environment-list-envs)
    - [11.5 Dependency Management (`deps`)](#115-dependency-management-deps)
    - [11.6 Help Display (`--help`)](#116-help-display---help)
    - [11.7 Synchronization (`sync`)](#117-synchronization-sync)
    - [11.8 Command Invocation (`cmd`)](#118-command-invocation-cmd)
    - [11.9 Interactive Session (`repl`)](#119-interactive-session-repl)
    - [11.10 Secret References (`secrets`)](#1110-secret-references-secrets)
    - [11.11 Formatting (`fmt`)](#1111-formatting-fmt)
    - [11.12 Signals](#1112-signals)
    - [11.13 Servers (`lsp`, `otel`)](#1113-servers-lsp-otel)
  - [12. Observability](#12-observability)
    - [12.1 Observation Targets and Design Principles](#121-observation-targets-and-design-principles)
    - [12.2 Execution Log](#122-execution-log)
    - [12.3 Command Execution Log](#123-command-execution-log)
    - [12.4 Stack Traces](#124-stack-traces)
    - [12.5 Trace Identifier](#125-trace-identifier)
    - [12.6 Execution Event Output](#126-execution-event-output)
    - [12.7 In-flight Diagnostics](#127-in-flight-diagnostics)
    - [12.8 Protection of Sensitive Information and Retention Policy](#128-protection-of-sensitive-information-and-retention-policy)
    - [12.9 Run Summary](#129-run-summary)
    - [12.10 Trace Export](#1210-trace-export)
    - [12.11 Log Export](#1211-log-export)
  - [13. Serialization Conventions](#13-serialization-conventions)
    - [13.1 Data Values](#131-data-values)
    - [13.2 Function Values](#132-function-values)
    - [13.3 Execution Events](#133-execution-events)
  - [14. Error System](#14-error-system)
    - [14.1 Error Classification](#141-error-classification)
    - [14.2 Error Code Conventions](#142-error-code-conventions)
    - [14.3 Minimum Requirements for Diagnostic Information](#143-minimum-requirements-for-diagnostic-information)
    - [14.4 Static Errors](#144-static-errors)
    - [14.5 Runtime Errors](#145-runtime-errors)
    - [14.6 External I/O Errors](#146-external-io-errors)
    - [14.7 Recoverability and Propagation Rules](#147-recoverability-and-propagation-rules)
    - [14.8 Correspondence to CLI Exit Codes](#148-correspondence-to-cli-exit-codes)
  - [15. Built-in Library](#15-built-in-library)
    - [15.1 Provision Policy](#151-provision-policy)
    - [15.2 Numeric Operations](#152-numeric-operations)
    - [15.3 String Operations](#153-string-operations)
    - [15.4 Array, Map, and Record Operations](#154-array-map-and-record-operations)
    - [15.5 Command Execution Functions](#155-command-execution-functions)
    - [15.6 Parallel and Asynchronous Helper Functions](#156-parallel-and-asynchronous-helper-functions)
    - [15.7 Error Handling Functions](#157-error-handling-functions)
    - [15.8 Serialization and Type-Migration Helper Functions](#158-serialization-and-type-migration-helper-functions)
    - [15.9 Environment Access and Secret Marking Functions](#159-environment-access-and-secret-marking-functions)
    - [15.10 Path Operations](#1510-path-operations)
    - [15.11 Filesystem Functions](#1511-filesystem-functions)
    - [15.12 Diagnostic Output Functions](#1512-diagnostic-output-functions)
    - [15.13 Nondeterministic Functions](#1513-nondeterministic-functions)
    - [15.14 Error Contract](#1514-error-contract)
  - [16. Examples](#16-examples)
    - [16.1 Minimal Program](#161-minimal-program)
    - [16.2 Functions with Type Annotations](#162-functions-with-type-annotations)
    - [16.3 Higher-Order Functions and Composition](#163-higher-order-functions-and-composition)
    - [16.4 Arrays, Maps, and Records](#164-arrays-maps-and-records)
    - [16.5 Procedural Notation and Command Execution with Environments](#165-procedural-notation-and-command-execution-with-environments)
    - [16.6 Asynchronous Execution](#166-asynchronous-execution)
    - [16.7 CLI Execution Examples](#167-cli-execution-examples)
    - [16.8 Execution Event Example](#168-execution-event-example)
    - [16.9 Error Handling and Exit Codes](#169-error-handling-and-exit-codes)
  - [Appendix A. Command Schemas](#appendix-a-command-schemas)

## 1. Introduction

### 1.1 Purpose

Lask aims to express tasks as functions and to describe automation and CI/CD execution in a single consistent language. This specification defines syntax, types, evaluation, input/output, and observability so that implementers, users, and tool developers can share the same semantics.

The design goals of Lask are as follows.

- Declarative expressiveness centered on function composition
- Readability that allows users accustomed to procedural styles to adopt the language incrementally
- Safety through pre-execution verification (syntax, references, types)
- Reproducibility by absorbing differences between execution environments
- High observability through execution logs and traces

### 1.2 Intended Audience

The intended audience of this specification is as follows.

- Developers implementing language processors (parsers, type checkers, executors)
- Developers implementing peripheral tools such as CLI, LSP, REPL, and log collection
- Users and operators designing operational rules that conform to the language specification

### 1.3 Scope of the Specification

This specification covers the following.

- Lexical specification, syntactic specification, and type system
- Declarations, expressions, modules, and control structures
- Static semantics and dynamic semantics
- CLI specification, standard input/output, and execution environments
- Serialization conventions, the error system, and observability (logs/traces/events)

### 1.4 Out of Scope

The following are outside the scope of this specification.

- Optimization techniques that depend on specific implementations
- Choice of implementation language and libraries
- Concrete operational infrastructure configuration (cloud products, middleware selection)
- Organization-specific deployment procedures and approval flows
- Compatibility and migration policy (specified in `compatibility.md`)

### 1.5 Relationship to the Requirements Definition Document

`requirements.md` is the higher-level document that defines the requirements to be satisfied, and this specification is the normative document that translates those requirements into an implementable language specification. If there is a discrepancy between the requirements and this specification, the intent of the requirements document takes precedence and the specification is updated.

### 1.6 Terminology

This section defines the principal terms used in this specification.

- Function: An evaluation unit that receives input and returns a value. The basic unit of execution in this specification.
- Task: A colloquial term used in practice; in Lask, an execution target expressed as a function.
- Module: A source-file unit consisting of a set of declarations and imports.
- Execution environment: The target context in which commands are executed. Specified by environment expressions: `#local`, an image reference such as `#alpine:3.20`, or a recipe path such as `#./images/build/Dockerfile`.
- Project file: `lask.json` (Chapter 5), which declares external Lask source code fetched over the internet.
- Lock file: `lask.lock.json` (Chapter 5), which records the resolution of the whole dependency graph and of the container images it requires.
- Execution event: A time-series record unit representing calls, return values, and failures.
- Serialization: The process of converting a value into an external representation so that it can be stored and transferred.
- Core expression: An expression remaining after static expansion of syntactic sugar (7.6). The evaluation target of the dynamic semantics (Chapter 8).
- Syntactic sugar: Surface syntax that is normalized into core expressions. Only the semantics of the expressions after normalization are normative (7.6).
- Core function: A built-in function that is the normalization target of syntactic sugar, or is integral to a language feature. Syntactic sugar refers to it directly, whatever its name is bound to in scope (7.6), so a user definition of the same name shadows it for ordinary references only (7.2).
- Built-in library: The set of built-in symbols available without explicit imports (Chapter 15).
- Pre-execution error: A failure detected and reported before function evaluation begins (environment resolution, argument binding, etc.).
- Runnable: An execution environment together with run options for its container, such as `memory` or `network` (6.7, 15.5). An `Environment` is a `Runnable` with no options, so wherever a command takes a `Runnable`, an `Environment` may be given.
- Command declaration: A top-level `command { "<word>", ... } on <environment>` declaration (Chapter 5), which assigns an execution environment to programs by name, so that a command naming one of them needs no `[env]` of its own.
- Command word: The name of a program that a command declaration registers, together with the environment that provides it (Chapter 5). A module has the command words it declares and those it imports.
- Dispatch: Choosing the execution environment of a command written without `[env]` by matching the programs its command string runs against the module's command words (10.9).
- Secret binding: A binding whose name is marked `!!`, whose value is masked wherever it appears in what the implementation writes to stderr (6.10, 12.8).
- Materialization: Making an image the program requires present on the container engine (10.10), by pulling a registry reference or building a recipe, and recording the result in the lock file (10.3). Only `sync` materializes images (11.7).

## 2. Notation

This chapter defines how to read the EBNF notation used throughout the specification document, and how its Lask examples are marked.

```ebnf
Production  = production_name "=" [ Expression ] "." .
Expression  = Alternative { "|" Alternative } .
Alternative = Term { Term } .
Term        = production_name | token [ "…" token ] | Group | Option | Repetition .
Group       = "(" Expression ")" .
Option      = "[" Expression "]" .
Repetition  = "{" Expression "}" .
```

How to read the EBNF:

- `A = B .` means "`A` is defined as `B`".
- `|` denotes alternation.
- `{ X }` denotes zero or more repetitions of `X`.
- `[ X ]` denotes that `X` is optional.
- `( X )` denotes grouping.
- `"..."` denotes a terminal symbol (a literal string).
- `production_name` denotes a nonterminal symbol (a reference to another production rule).

Lask examples:

- A code block marked `lask` is a complete module: on its own, as `main.lask`, it passes `lask check`.
- A code block marked `lask fragment` is not: it is an excerpt, an equivalence written with `(* ... *)` between its two sides, or a module that relies on files or dependencies the example does not show.

## 3. Lexical Specification

This chapter defines the lexical elements that constitute source code.

Common lexical elements:

- `unicode_char` is a terminal symbol representing any Unicode scalar value except a newline.
- `newline` is a newline (U+000A). Implementations may treat CRLF (U+000D U+000A) as a single newline.

### 3.1 Comments

This specification defines two kinds of comments: line comments and block comments.

```ebnf
line_comment  = "//" { unicode_char } .
block_comment = "/*" { unicode_char | newline | block_comment } "*/" .
```

Rules:

- Because `unicode_char` does not include newlines, a line comment ends immediately before a newline.
- Because a block comment may contain `newline`, it can span multiple lines.
- By including `block_comment` itself in the definition of `block_comment`, nesting of block comments is permitted.
- Permitting nesting allows temporarily commenting out a large region without breaking existing internal `/* ... */` comments.
- Implementations must track the comment depth and must determine comment termination only at the outermost `*/`.

Documentation comments:

The contiguous block of comments directly above a declaration (Chapter 5) is the documentation comment of that declaration. No dedicated syntax is introduced; both line comments and block comments participate.

- The block is the run of comments that ends on the line immediately above the declaration and continues upward without a gap. A blank line or any other token terminates the block.
- The comment markers (`//`, `/*`, `*/`) are stripped and the remaining lines are joined with newlines.
- The first paragraph (up to the first blank line) is the **summary**. It is used wherever a single line is required, such as the function list of 11.6.
- The paragraphs that follow, up to the first tag line, are the **description**.
- A line whose first non-space character is `@` is a **tag line**. The following tags are defined.
  - `@param <name> <text>`: documentation for the parameter `<name>`. `<name>` is matched after the name mapping of 11.2, so both `out_dir` and `out-dir` designate the same parameter.
  - `@return <text>`: documentation for the return value.
  - `@example <text>`: a usage example. Multiple occurrences are permitted and are displayed in order of appearance.
  - `@hidden`: excludes the declaration from listings (11.6). Help requested by name is still displayed.
- Unknown tags are not errors; they are carried through into the description as written (forward compatibility).
- An `@param` that names a parameter the declaration does not have is not an error either. It is reported as the advisory diagnostic `W-DOC-PARAM-UNKNOWN` (14.2).
- Documentation comments have no effect on static or dynamic semantics. They are consumed by editor integration (`lsp serve`) and by help display (11.6).

### 3.2 Identifiers

```ebnf
identifier = lower_id | upper_id .
lower_id   = ( "a" … "z" | "_" ) { letter | decimal_digit | "_" } .
upper_id   = "A" … "Z" { letter | decimal_digit | "_" } .
letter        = "A" … "Z" | "a" … "z" .
decimal_digit = "0" … "9" .
```

Rules:

- Identifiers cannot contain `-`. Because `-` is always interpreted as a binary operator (6.2), `a-b` is unambiguously parsed as `a - b` (subtraction).
- The two are told apart by their first character alone. An identifier that begins with `_` is a `lower_id`, whatever follows: `_X` is the name of a value, and no type, type alias or type parameter is named with a leading `_`. Since a type head of `case` (6.4) is recognized by its leading `upper_id`, `_X` written there is a value head.
- Multi-word identifiers are composed in snake case using `_` (`show_version`).
- The name mapping for calling functions from the CLI with `-`-separated names (`show-version`) is defined in 11.2. Because identifiers cannot contain `-`, this mapping is collision-free.

### 3.3 Literals and Environment Tokens

```ebnf
literal     = null_lit | bool_lit | number_lit | string_lit .
null_lit    = "null" .
bool_lit    = "true" | "false" .
number_lit  = decimal_digit { decimal_digit } [ "." decimal_digit { decimal_digit } ] .
string_lit  = raw_string_lit | interpreted_string_lit .
raw_string_lit         = "'" { raw_char | newline } "'" .
interpreted_string_lit = '"' { string_char | interpolation } '"' .
interpolation          = "#{" Expression "}" .
env_head    = "#" env_char { env_char } .
env_char    = letter | decimal_digit | "/" | ":" | "." | "-" | "_" | "@" .
```

`env_head` is a lexical token dedicated to environment expressions (6.7) that is not included in `literal`; this section defines only its lexical rules.

Among string literals, `raw_string_lit` is called a raw string and `interpreted_string_lit` is called an interpreted string.

String character classes and termination rules:

- `raw_char` is a `unicode_char` excluding `'`. A raw string may contain newlines (`newline`), but no means is provided to include `'` itself. When a string containing `'` is needed, use an interpreted string.
- `string_char` is a `unicode_char` excluding `"`, `\`, and newlines, or an escape sequence. A newline cannot be included directly in an interpreted string; use `\n` instead.
- A string literal terminates at the first matching closing quote that appears.

Lexical rules:

- Whitespace (spaces, tabs) is treated as a token separator except inside string literals, command strings (6.6), and comments.
- Consecutive whitespace is treated as equivalent to a single separator.
- A newline is treated as an independent token (`newline`); at the top level it marks the end of a declaration (the declaration termination rules of Chapter 5), inside a `do` block it marks the end of a statement (the statement termination rules of 6.5), and in a command execution expression that is not braced it marks the end of the command string (6.6). However, a newline that falls under the continuation rules of 6.5 is ignored in the same way as token-separating whitespace.
- Consecutive newlines (blank lines) are treated as equivalent to a single newline token. Blank lines produce no declarations or statements.
- Comments are treated the same as whitespace for the purposes of lexical analysis.
- A line comment ends at a newline, and a block comment is enclosed by `/*` and `*/`.
- Number literals do not include a sign. A negative number is written with unary minus (6.2), `-1`, which is the expression `0 - 1` and not a literal. `+` is always a binary operator.
- A number literal beyond the range of `Number` (4.1) is a syntax error, reported where the literal starts. One too small to tell from zero is `0`.
- `env_head` is the leading token of an environment expression (6.7) and is read with longest match. It terminates at the position where a character that is not an `env_char` (whitespace, `]`, `,`, `)`, `}`, etc.) appears.
- A `#` not followed by at least one `env_char` is a lexical error (except for the interpolation opener `#{` inside interpreted strings and command strings).
- The character set of `env_char` is defined so that any Docker image reference including registry, repository, tag, and digest can be written. `@` is included for digest specification (e.g. `#alpine@sha256:...`). It also covers a relative path to a Dockerfile (`#./images/build/Dockerfile`, 6.7).
- A path in an `env_head` cannot contain whitespace or any character outside `env_char`; a Dockerfile meant to be named by one must be placed at a path that can be written.

Reserved words:

- The following words are reserved words and must not be used as identifiers.
- `import`, `export`, `internal`, `from`, `as`, `type`, `command`, `do`, `async`, `await`, `if`, `else`, `case`, `for`, `return`, `try`, `catch`, `finally`, `true`, `false`, `null`
- `return` is reserved but begins no construct: Lask has no return statement (6.5). It is kept so that a program written as in another language is told what to write instead, by a syntax error (`E-SYNTAX-UNEXPECTED-TOKEN`) rather than an undefined name.
- `on` is not a reserved word. It is a contextual keyword recognized only within a command declaration (Chapter 5), directly after the closing brace of its command words, where no other token may appear; it remains usable as an identifier elsewhere. Because the position is lexical, an editor can show `on` as a keyword there without elaborating the module.
- `within` is not a reserved word either. It is a contextual keyword recognized in two positions only (Chapter 5): at the start of a top-level declaration, directly followed by `{`, by an `upper_id`, or by a `lower_id` and `.`, and in a function declaration, after its parameter list and return type and before its `=`. Neither position admits an identifier, so `within` remains usable as an identifier everywhere else.
- `access` is a contextual keyword of the same kind, recognized only at the start of a top-level declaration, after its visibility marker if it has one, directly followed by an `upper_id` (Chapter 5). No declaration named `access` is followed by one, so `access` remains usable as an identifier everywhere else.
- `class` and `instance` are contextual keywords of the same kind, recognized only at the start of a top-level declaration directly followed by a `lower_id` (4.6). No declaration named `class` or `instance` is followed by one, so both remain usable as identifiers everywhere else.
- `where` is a contextual keyword recognized only directly after the type of an annotation or of a type alias (4.7), where no identifier can follow, and remains usable as an identifier everywhere else. A `!!` directly after it makes it `where!!`, an assumed refinement (4.7). `it` is a keyword inside the predicate that follows it, and an ordinary identifier everywhere else.
- `stdin` is not a reserved word but is a reserved identifier (9.3), and must not be declared or rebound in user code.

String interpolation:

- String interpolation can be used only in interpreted strings (`"..."`).
- Interpolation starts with `#{` and ends with the matching `}`.
- The interpolated part is lexed and parsed as an `Expression`.
- Raw strings (`'...'`) do not perform interpolation; their contents are treated as the string value as-is.

Escape sequences:

- Escape sequences are valid only in interpreted strings.
- The minimum supported escapes are `\\`, `\"`, `\n`, `\r`, `\t`.
- Unicode escapes are supported in the `\u{HEX}` form (`HEX` is one or more hexadecimal digits). `HEX` names a Unicode scalar value: one greater than `10FFFF`, or a surrogate (`D800` to `DFFF`), which is not a character, is a syntax error.
- Raw strings perform no escape processing.

## 4. Type System

This chapter defines the types of values that Lask handles, type annotations, type inference, and type compatibility.

### 4.1 Classification of Types

- Base types
  - `Any`: A general-purpose type that accepts any value
  - `Number`: Integers and floating-point numbers, within the range of a finite IEEE 754 double (below)
  - `String`: UTF-8 strings
  - `Bool`: Boolean values
  - `Null`: Absence of a value
  - `Void`: Absence of a return value
  - `Environment`: The execution environment of commands (Chapter 10): where a command runs, and in which image. It holds a special position distinct from the other base types in that its values are constructed only by environment expressions (6.7) and its serialization is limited to a metadata representation (4.5, 13.1).
  - `Runnable`: An environment together with the run options it is run with (10.2): what a command execution needs. Its values are constructed only by `runnable` (15.5) and its sugar `#head{...}` (6.7), and as the session `with_container` gives its body (15.5). `Environment` conforms to it (4.4); serialization is as for `Environment`.
- Composite types
  - `Array<T>`: An array whose element type is `T`
  - `Map<K, T>`: A map with keys of type `K` and values of type `T`. `K` is keyable (4.4): `String` or `Number`
  - `Record<field1: T1, field2: T2, ...>`: A record with fixed fields
  - `AsyncHandle<T>`: A handle referring to the result `T` of an asynchronous execution
  - `Function<T1, T2, ..., R>`: A function type consisting of positional parameters only. The last type argument is the return type.
- Union types
  - `T1 | T2 | ...`: A type whose values are the values of any one of its members. It is how a value that may be absent is typed (`String | Null`), and it is the only type former whose members are types of the program's own choosing rather than a fixed shape.

The range of `Number`:

- A `Number` is a decimal of magnitude at most `1.7976931348623157e308`, the largest finite double to its shortest decimal. There is no infinity and no NaN.
- A number beyond the range is refused where it would become a value: a number literal is a syntax error (3.3); a number decoded from text, by `to_number` (15.3), `from_json` or `decode` (15.8), is `E-IO-DATA-DECODE`; a command-line argument is `E-CLI-USAGE` (11.2); and the result of an arithmetic operation (6.2, 15.2) is `E-RUNTIME-VALUE`.
- A nonzero number of magnitude below `5e-324`, the smallest positive double to its shortest decimal, is `0` wherever it enters: such a number is read as `0`, and an arithmetic result that small is `0`, as a double would round it.
- The range keeps every number one with a double, and one whose decimal text (13.1) has a bounded length: an exact decimal of `1e1000000000` would take a billion digits to write.

### 4.2 Type Syntax

```ebnf
Type              = UnionType .
UnionType         = SingleType { "|" SingleType } .
SingleType        = BaseType | ArrayType | MapType | RecordType | AsyncHandleType | FunctionType | NamedType .
BaseType          = "Any" | "Number" | "String" | "Bool" | "Null" | "Void" | "Environment" | "Runnable" .
ArrayType         = "Array" "<" Type ">" .
MapType           = "Map" "<" Type "," Type ">" .
RecordType        = "Record" "<" [ RecordFieldType { "," RecordFieldType } ] ">" .
RecordFieldType   = ( lower_id | string_lit ) [ "?" ] ":" Type .
AsyncHandleType   = "AsyncHandle" "<" Type ">" .
FunctionType      = "Function" "<" Type { "," Type } ">" .
NamedType         = ( upper_id | QualifiedNamedType ) [ TypeArgs ] .
QualifiedNamedType = lower_id "." upper_id .
TypeArgs          = "<" Type { "," Type } ">" .
TypeParams        = "<" TypeParam { "," TypeParam } ">" .
TypeParam         = upper_id [ ":" Bound ] .
Bound             = BoundPart { "+" BoundPart } | Type .
BoundPart         = NamedBound | ClassName .
NamedBound        = "comparable" | "orderable" | "stringifiable" | "keyable" .
TypeAliasDecl     = "type" upper_id [ TypeParams ] "=" RefinedType .
```

`RefinedType`, a type with a predicate on its values, is defined in 4.7.

Representation of Function types:

- `Function<T1, T2, ..., R>` denotes a function type that takes `T1, T2, ...` in positional order and returns `R`.
- `AsyncHandle<T>` denotes a reference to a result `T` of an asynchronous execution that is in progress or completed.
- `Function<R>` denotes a function that takes no arguments.

Definition of named types:

- Named types are defined by the type alias declaration `type`.
- The names the grammar reads as types of its own — those of `BaseType` (`Any`, `Number`, `String`, `Bool`, `Null`, `Void`, `Environment`, `Runnable`) and of the type constructors (`Array`, `Map`, `Record`, `AsyncHandle`, `Function`) — always denote those types, so no type alias and no type parameter can take one. Declaring one is a duplicate definition error (`E-NAME-DUPLICATE`), as declaring a built-in type alias (`Error`, `CommandResult`, ...) is.
- The form is `type TypeName = Type`, or `type TypeName<A, B> = Type` for an alias with parameters (below).
- A type alias defined in another module is referenced either by its bare name (`upper_id`), after bringing it in with a named import, or, when the defining module is brought in with a namespace import (5), qualified as `namespace.TypeName` (`QualifiedNamedType`). Either form takes type arguments where the alias has parameters (`m.Pair<Number, String>`). The two forms name the same declaration; a module may use either, or both, for the same type. `namespace` must be a namespace bound by a `NamespaceImport` in the current module, and `TypeName` must be a public type alias of the module that namespace refers to (5, "Public scope and visibility"); otherwise it is an undefined reference error. `QualifiedNamedType` is recognized only in type-annotation position (wherever `Type` appears in this grammar) — it does not extend to a namespace chain (`m.n.TypeName`) and does not change how `namespace.symbol` is resolved as a value or function reference (7.2).
- Example: `type Strings = Array<String>`
- Example: given `import * as m from "./lib.lask"` and a public `type Config = Record<...>` in `lib.lask`, `m.Config` denotes that type.

Type parameters:

- A function declaration (5) and a type alias may declare type parameters, written `<T>` or `<A, B>` after the name, and so may a lambda, after its `\` (6.1). Within their scope, each stands for a type that the use site determines.
- An `upper_id` in type position resolves to a type parameter when one of that name is in scope, and to a `NamedType` otherwise. A qualified `namespace.TypeName` is never a type parameter.
- A type parameter's scope is: for a function or a lambda, its parameter types, its return type, and the type annotations inside its body (6.5); for a type alias, the right-hand side of the alias.
- Declaring a type parameter whose name is that of a type alias visible at the declaration, or of a type the grammar reads as its own (above), is a duplicate definition error (`E-NAME-DUPLICATE`). Shadowing is not permitted, so a type name means one thing throughout a declaration.
- A type parameter that appears in no position is permitted. Nothing determines it and nothing needs to, unless it is bounded by a class, `orderable` included: then a call would have to say which instance it means, and it has to appear in a parameter or the result (4.6).
- Type parameters are not written at a use site: a call instantiates them from the argument types and the expected type (4.4), and there is no syntax for giving them explicitly.

Bounds:

- A type parameter may carry a **bound**, written after a `:`, which limits the types it may be instantiated to (4.4). One parameter has at most one bound, and that bound may join named bounds and classes with `+`: `<T: orderable + stringifiable>` admits the types that satisfy both, and gives what each gives. A type bound stands alone: one joined with `+` is ill-formed (`E-TYPE-ILLFORMED`).
- A **named bound** is one of four predicates, written in lower case:
  - `comparable`: the comparable types of 6.2.
  - `orderable`: the types `sort` orders (15.4): `Number` and `String`, and each type with an instance of `orderable` (4.6), which is a class.
  - `stringifiable`: the stringifiable types of 6.6.
  - `keyable`: the types a map may be keyed by (4.4): `String` and `Number`.
- The set of named bounds is closed: a program cannot declare one. A named bound is recognized only in bound position. There it cannot be mistaken for a type, since no type is written in lower case, and elsewhere the words are ordinary identifiers.
- A **class bound** names a class (4.6), by a `lower_id` that is not a named bound or by a namespace member `m.ord`, and admits the types that have an instance of it. Any other lower-case word in bound position is an undefined reference error (`E-NAME-UNDEFINED`).
- A **type bound** is any other type. It admits the types that conform to it (4.4), so `<T: Number | String>` admits `Number`, `String` and `Number | String`. It may be written through a type alias, which is how a program defines a bound of its own:

  ```lask
  type Key = Number | String

  label<T: Key>(x: T): String = "key #{x}"
  ```

- A type bound must not mention a type parameter, and must not be `Void`. Either is a static error (`E-TYPE-ILLFORMED`).
- A named bound and a type bound are restrictions on use sites: a type satisfies one by what it is, by the rules of the section that defines the predicate, and there is nothing to declare for it. A class bound is satisfied by an instance declared for the type (4.6).

```lask
largest<T: orderable>(xs: Array<T>): T = last(sort(xs))

dedupe<T: comparable>(xs: Array<T>): Array<T> = unique(xs)

type Index<K: comparable> = Array<Record<key: K, at: Number>>
```

Parameterised type aliases:

- `type Pair<A, B> = Record<first: A, second: B>` declares an alias with parameters, referenced as `Pair<Number, String>`.
- The number of type arguments must equal the number of declared parameters. A parameterised alias referenced without arguments, a plain alias referenced with them, and a count mismatch are all static errors (`E-TYPE-ARITY`).
- A reference expands by substituting the arguments for the parameters, and well-formedness (below) is checked on the result, so that `type Bad<A> = Array<A>` is legal while `Bad<Void>` is `E-TYPE-ILLFORMED` at the position that wrote it.
- The prohibition on a self-referencing alias (below) is unchanged and applies to the alias name however many parameters it takes.
- Examples: `type Opt<A> = A | Null`, `type Table<V> = Map<String, Array<V>>`.

Union types:

- `T1 | T2 | ...` denotes the type whose values are the values of any one member. `String | Null` is the type of a `String` that may be absent.
- Because every production above is defined in terms of `Type`, a union may appear wherever a type may: as a type argument (`Array<String | Null>`), as a record field type (`Record<tag: String | Null>`), in a parameter or return position of a function type (`Function<String, String | Null>`), and as the right-hand side of a type alias (`type OptionalName = String | Null`).
- `|` separates the members of a union only in type position. It is unrelated to the logical operator `||` (6.2), and a union must be written with its members separated (`String | Null`, not `String||Null`).

Canonical form of a union:

Type identity is structural (4.4), so every union is reduced to a canonical form when it is constructed. Two type expressions denoting the same union are therefore the same type, and print identically in diagnostics.

- Flattening: a union is never a member of a union. The type syntax has no parenthesized type, so nesting arises only through a type alias: given `type AB = A | B`, the type `AB | C` is `A | B | C`.
- Deduplication: repeated members are kept once. `A | A` is `A`.
- Collapsing: a union of one member is that member.
- Absorption by `Any`: `Any | T` is `Any`, because every type already conforms to `Any` (4.4). `Any | Null` is therefore `Any`.
- Ordering: members are held in a fixed order, so that `String | Null` and `Null | String` denote the same type. Members are ordered by the order in which their type forms are listed in 4.1, and two members of the same form by their rendered notation, except that `Null` is always last. The order is total, so the canonical form of a union is unique.

Well-formedness of a union:

- `Void` must not be a member of a union (`E-TYPE-ILLFORMED`), as in every other position other than a function return type and the type argument of `AsyncHandle`.
- Every member of a union must be a data type: `Number`, `String`, `Bool`, `Null`, `Environment`, `Runnable`, `Any`, and `Array` / `Map` / `Record` composed of them — the same set that `cast` may target (15.8). A data type is not necessarily directly serializable: `Environment` and `Runnable` are written as tagged metadata (4.5). A union having a member that contains `Function<...>` or `AsyncHandle<T>` is a static error (`E-TYPE-ILLFORMED`).
- The reason for the second rule is that a union is only useful if a program can get back out of it, and both ways out — the runtime type check of `cast` (15.8) and the type dispatch of `case` (6.4) — are defined for data types alone. A type such as `Function<Number, Number> | Null` would be inhabited but unusable, and it is rejected where it is written rather than where it is used.

Optional fields:

- A `?` after a field name declares the field **optional**: the key may be absent from the value. Without it the key must be present. The marker qualifies the key, and the field's type qualifies the value, so the two questions a record field raises are asked separately and answered separately.

| Written | Key | Value |
| --- | --- | --- |
| `a: String` | must be present | a `String` |
| `a: String \| Null` | must be present | a `String` or null |
| `a?: String` | may be absent | a `String` when present |
| `a?: String \| Null` | may be absent | a `String` or null when present |

- An absent key and a null value are different things and stay different: an absent optional key is not a null, and a null is not an absent key. Where the difference is observable is at the two boundaries — `cast` accepts a value whose optional keys are missing and rejects one whose required keys are (15.8), and serialization omits an absent optional field while writing an explicit `null` for a null one (13.1).
- `?` may be written on a field name in either form, `a?: String` or `"X-Api-Key"?: String`, and nowhere else in a type: it is not a type suffix. (In an expression, `?` is the conditional operator, 6.2.)
- Reading an optional field yields `T | Null`, an absent key reading as null (6.8). In memory, then, a program sees the two cases the same way; a program that must tell them apart moves the record to a `Map<String, T>` with `cast` and asks `has_key` (15.4).

Record field names:

- Field names may be written in identifier form (`lower_id`) or string literal form (`string_lit`). Identity is determined by comparison as strings, and `Record<name: String>` and `Record<"name": String>` denote the same type.
- Names that do not conform to `lower_id` (e.g. `"APP_ENV"`, `"X-Api-Key"`) can be written only in string literal form.
- String literals used in type notation and as object literal keys must not contain interpolation (`#{...}`).
- Duplicate field names within the same record type or the same object literal (including collisions between identifier form and string literal form) are a static error (`E-TYPE-FIELD-DUPLICATE`).
- Access to field names that do not conform to `lower_id` uses string literal indexing (6.8).
- A reserved word (3.3) is not usable as an identifier and therefore not as a field name in identifier form. A field whose name is a reserved word (`internal`, `export`, `type`, ...) is written in string literal form (`Record<"internal": Bool>`, `{"internal": true}`) and read by string literal indexing (6.8).

Type well-formedness rules:

- `Void` may appear only in the return-value position of a function type (`Function<..., Void>`) and as the type argument of `AsyncHandle<Void>`. Its appearance as a type argument of `Array` or `Map`, as a record field type, as a member of a union, or in a parameter position of a function type is a static error (`E-TYPE-ILLFORMED`).
- All types constructed during type checking, including every instantiation of a type variable (4.4), must satisfy these well-formedness rules (e.g. an instantiation making the result type of `map` be `Array<Void>` is `E-TYPE-ILLFORMED`; constructing `AsyncHandle<Void>` via `spawn` is legal).
- A type alias (`TypeAliasDecl`) must not reference itself directly or indirectly (recursion and mutual recursion are prohibited). A violation is a static error (`E-TYPE-ILLFORMED`). This rule guarantees that expansion of `NamedType` (4.3) always terminates in a finite number of steps.

Examples:

- Base types
  - `Number`
  - `String`
  - `Environment`
- Array types
  - `Array<Number>`
  - `Array<Record<name: String, age: Number>>`
- Map types
  - `Map<String, String>`
  - `Map<Number, Array<Number>>`
- Record types
  - `Record<name: String, age: Number>`
  - `Record<env: Environment, tags: Array<String>>`
  - `Record<"APP_ENV": String, "REGION": String>`
- Function types
  - `Function<Number, Number, Number>`
  - `Function<String, Record<message: String, ok: Bool>>`
  - `Function<Number>`
- Union types
  - `String | Null`
  - `Number | Null`
  - `Array<String> | Null`
  - `Record<ok: Bool> | Null`
- Named types
  - `Strings` (`type Strings = Array<String>`)
  - `User`
  - `BuildConfig`
  - `tf.TfOutputs` (qualified reference to a public type alias `TfOutputs` of the module bound to the namespace `tf`)

### 4.3 Type Annotations and Inference

Type annotations are optional, and the following type inference rules apply where annotations are absent.

- When an annotation is given, the annotation takes precedence, and the inferred type must conform (per the conformance relation of 4.4) to the annotated type.
- Type annotations (on variables, parameters, and return values) and the argument types of a callee propagate as the expected type for the corresponding expression, and are used for the expected-type-directed checking of literals (described below).
- A number literal is `Number`, a string literal is `String`, a boolean literal is `Bool`, and the `null` literal is `Null`. An environment expression `#...` (6.7) is `Environment`.
- An optional field is never inferred: a record literal with no expected type infers every key it gives as required (`{a: 1}` is `Record<a: Number>`), so an optional field, like a union, appears only where it was written.
- A union type is inferred in two cases only: the join with `Null` (below), and the type of a parameter inferred from its uses (Inference of parameter types, below), which is a part of the types written at those uses. Everywhere else it is the type of an expression only where an annotation or a callee's signature says so, and the rules below are unchanged by the existence of unions: a heterogeneous array literal is still `Array<Any>` and not an array of a union, and two branches of differing types are still a type error rather than a union of the two. This keeps every union in a program one that someone wrote, or one that says no more than that a value may be absent.
- Join with `Null`: the branches of one expression are the two branches of an `IfExpr` (6.4) or of a conditional expression `c ? a : b` (6.2), the arms of a `CaseExpr` (6.4), and the body and the `catch` block of a `TryExpr` (6.9). When they are checked with no expected type, and every branch whose type is not `Null` has one same type `T`, the type of the whole expression is `T | Null`, reduced to canonical form (4.2), when some branch is `Null`, and `T` when none is; when every branch is `Null`, it is `Null`.
  - `T` must be a data type (4.2), as every member of a union must be: a branch of a function type, of `AsyncHandle<T>`, or of `Void`, joined with a `Null` branch, is `E-TYPE-ILLFORMED`. This holds where the value is used. A statement that is not the last of its block discards its value (6.5), and there `T` may be any type, which is then the type of the statement, as for an `if` without `else` (6.4). The branches must still agree otherwise: a discarded `if (c) { 1 } else { "a" }` is a type error all the same.
  - A `T` that already admits `Null`, or is `Any`, is unchanged by the join.
  - So `if (c) { "x" } else { null }` and `c ? "x" : null` are `String | Null`, and `case (s) { "a" -> 1; else -> null }` is `Number | Null`, which is also what an `if` without `else` is (6.4). Any other difference between the types of branches is a type error, as before: `if (c) { 1 } else { "a" }` is not `Number | String`.
  - With an expected type, each branch is checked against it (below), and the join plays no part.
- Branches of conforming types: when the branches of one expression (above) are checked with no expected type, and the types of the branches that are not `Null` differ, but one of them is a type every other conforms to (4.4), the type is that one, joined with `Null` by the rule above where a branch is `Null`. So `c ? names : maybe_names` and `c ? maybe_names : names`, with `names: Array<String>` and `maybe_names: Array<String | Null>`, are both `Array<String | Null>`, and `if (c) { #alpine:3.20 } else { #alpine:3.20{ memory: "1g" } }` is `Runnable`. This builds no type of its own, unlike a union of the branches, so the order of the branches never decides the type.
- For an array literal `[e1, e2, ...]` with no expected type, the type of each element is inferred; if all are the same type `T`, the literal is `Array<T>`, and if heterogeneous, it is `Array<Any>`.
- When the expected type is `Array<T>`, if every element expression conforms to `T`, the literal's type is `Array<T>`. If any element does not conform, it is a type error.
- The empty array `[]` follows the expected type if one exists; with no expected type it is `Array<Any>`.
- When the expected type is a union of which exactly one member is an `Array<T>`, an array literal is checked against that member by the rules above, as an object literal is against its one `Record` or `Map` (below). So `f(--hosts: Array<String> | Null = null)` takes `f(hosts = [])`, an empty list of strings. Otherwise the literal is inferred as when there is no expected type, and the inferred type must conform to the union (4.4).
- For an object literal `{k1: e1, ...}` with no expected type, it is inferred as `Record<k1: T1, ...>` (`Ti` is the inferred type of each `ei`). When a key is a string literal, that string is the field name (per the record field name rules of 4.2).
- An object literal with an expected type is checked for consistency with the expected type by the following rules.
  - When the expected type is `Record<...>`: the literal must give every required field, may give any of the optional fields (4.2), and must give nothing else (key identity follows the field name rules of 4.2); each value expression must conform to the corresponding field type. A missing required key, an extra key and type nonconformance are type errors. A key written as `b?: String` may be omitted, and when written must hold a `String` -- `{b: null}` is a type error unless the field is `b?: String | Null`.
  - When the expected type is `Map<String, T>`: when every value expression conforms to `T`, the literal's type is `Map<String, T>`. If any value does not conform, it is a type error. The keys of an object literal are strings, so against a map with any other key type only the empty literal `{}` is well-typed; such a map is built with `from_entries` or `set` (15.4), and a literal with keys is a type error (`E-TYPE-MISMATCH`).
  - When the expected type is `Any`: inferred as `Record<...>` in the same way as when there is no expected type.
  - When the expected type is a union: if exactly one of its members is a `Record<...>` or a `Map<K, T>`, the literal is checked against that member by the rules above, so `f(): Record<a: Number, b?: String> | Null = {a: 1}` is well-typed. Otherwise the literal is inferred as when there is no expected type, and the inferred type must conform to the union (4.4).
  - Any other expected type is a type error.
- When the expected type is a union `U1 | ... | Un`, the expression is checked against it by the conformance relation of 4.4, and an expected type is propagated into the branches of an `IfExpr` and of a conditional expression `c ? a : b` (6.2), and the arms of a `CaseExpr` (6.4), unchanged. Therefore `f(): String | Null = if (c) { "x" } else { null }` is well-typed: each branch is checked against `String | Null`, and both `String` and `Null` conform to it.
- When a variable or function declaration has no annotation, the type of the right-hand-side expression is adopted as the declared type.
- When a function has no return-value annotation, the type of the function body is inferred as the return type.
- A lambda whose expected type is a function type `Function<T1, ..., Tn, R>` takes its parameter types from it where it writes none (as before), and, when it has no return-value annotation, its body is checked against `R` as an annotation would check it. So `a: Function<Number> = \() -> fail(error(3, "x"))` concretizes the `T` of `fail` from `R` (15.7), `\() -> []` against `Function<Array<Number>>` is a list of numbers, and `retry([0], \() -> cast(v))` in a position of type `Number` gives `cast` its target (15.8). The expected type of a lambda passed as an argument is the callee's parameter type instantiated so far (4.4); while `R` still holds a type variable, the body determines it instead.
- When a positional, variadic or required keyword parameter has no annotation, its type is inferred from how the body uses it (Inference of parameter types, below). A keyword parameter with a default value and no annotation takes the type of its default, as before.
- In a function call `f(a1, ..., an)`, `f` must resolve to `Function<T1, T2, ..., Tm, R>`, the argument binding must satisfy the rules of 7.5 (including keyword arguments and default-value completion), and each bound argument must conform to the type at the corresponding position. The result type is `R`.
- In the form `Function<T1, T2, ..., R>`, the last type argument is the return type, and the preceding ones are the positional parameter types.
- A `NamedType` is expanded into its `TypeAliasDecl` before type checking, and inference is performed on the expanded type.
- Overloading is not supported. One symbol has one function type.
- A type parameter may carry a named bound, a class bound or a type bound (4.2). An operation beyond what its bound gives is declared as a method of a class (4.6), or taken as an argument (`Function<T, T, Bool>` as an equality).
- A declaration may declare type parameters (4.2), and its annotations — including those on bindings inside its body — may mention them. They are instantiated per call by the rules of 4.4.

Inference of parameter types:

A parameter written without a type annotation is not `Any`: its type is the one the body of its function needs it to have. This holds for the positional, variadic and required keyword parameters of a function declaration and of a lambda, at top level or in a block. A lambda checked against an expected type takes its parameter types from it (6.1), as before, and infers none.

- **Uses.** Each place the body puts the parameter in a position that requires a type `U` — an argument of a callee whose parameter is `U`, an operand of an operator (6.2), the condition of `if` or `case`, the scrutinee of a `case` with value patterns (6.4) at the type of those patterns, an operand of `==`, `!=`, `<`, `<=`, `>` or `>=` (6.2) at the type of the other operand, the environment of a command (6.6), a binding or a return with an annotation, a field of a record literal with an expected type — is a *use* at `U`. A position that requires `Any`, such as the argument of `to_json` or `cast` (15.8), constrains nothing, since every type conforms to `Any`, and is not a use. The scrutinee of a `case` with type heads (6.4) is a use at `Any`: a type is dispatched on only in an `Any` or a union. When the scrutinee is the parameter itself, it is `Any` throughout the `case`, and each arm narrows it as it narrows an `Any` (6.4), so what an arm does with it is done with the narrowed value and is no use of the parameter: in `f(x) = case (x) { Number -> x + 1; else -> 0 }`, `x` is `Any`. A use outside the `case` that leaves the parameter a type other than `Any` or a union, such as `Number`, is a type error (`E-TYPE-MISMATCH`), whose diagnostic names the `case` and suggests an annotation. Compared with `null`, a parameter is used at no type; compared or ordered with another parameter whose type is inferred, the two have one type.
- **The inferred type** is the most general type that conforms (4.4) to every type the parameter is used at: the one a caller can pass the most values of. Used at `String` and at `String | Null`, a parameter is `String`; put at `Number` and at `Any`, it is `Number`; put only at `Any`, it is a type parameter (below), so that `wrap(x) = [to_json(x), x]` keeps the type of `x` in its result. A parameter used at two types that no type conforms to both of, such as `Number` and `String`, is a type error (`E-TYPE-MISMATCH`), whose diagnostic names both uses and suggests an annotation.
- **A use at a type that has a type variable** in it, as an argument of a generic function (4.4) or as the element of an array the function takes, gives the parameter that shape, with the variable left to be inferred in turn: `size(xs)` makes `xs` an `Array<a>` for an `a` still to be found. A use inside a lambda the parameter is passed to counts as any other use.
- **A parameter that is not used at any type**, or a variable of a shape left unconstrained, becomes a type parameter of the function (4.2): `identity(x) = x` is `identity<T>(x: T): T`. It is opaque in the body as a written type parameter is (4.4), and its bound is what the body needs of it: `comparable` when it is compared with `==` (6.2), `stringifiable` when it is interpolated (6.6), `orderable` when it is ordered (6.2, 15.4), and a class when it is passed where a type parameter bounded by the class is (4.6). A value of a type built of it, such as `[x]`, needs a class, or an order, through the parametric instance whose type that matches (4.6), and the parameter has the bounds that instance asks of the part it stands in: with `instance<T: orderable> orderable<Array<T>>`, `ordered(x) = [x] < [x]` is `ordered<T: orderable>(x: T): Bool`. Where its uses need more than one, it has each of them that no other of them entails, joined with `+` (4.2): `orderable` entails `comparable`, so a parameter both sorted and compared is `orderable`, and one sorted and interpolated is `orderable + stringifiable`. A lambda that is not bound to a name has no type parameters (4.4), so such a parameter of it is `Any`. Such type parameters are named `T`, `U`, `V`, ... in the order their parameters are written, skipping names in use, and are shown so in help (11.6) and in diagnostics.
- **A value put where the parameter is.** A parameter used at no type, which the body joins with values of one type, as the other branches of an `if` or a `case` (4.3) or as arguments a generic function needs to be of one type with it (4.4), has that type: `f(c: Bool, n) = c ? 0 : n` is `f(c: Bool, n: Number): Number`. `null` joins with any type and says nothing of it, so `c ? x : null` keeps `x` a type parameter.
- **What the body cannot tell.** A field access (`u.name`) or an index (`u[0]`, `u["X"]`) on a parameter whose type is not otherwise known, or a function value called with arguments, does not say what the whole type is: Lask has no record type open to further fields. It is a type error that asks for an annotation (`E-TYPE-ACCESS`, `E-TYPE-CALL`).
- **A parameter marked `!!`** (6.10) is used at `String | Null` by its marker, so it is `String` or `String | Null`.
- **Only the body decides.** The type of a function does not depend on how it is called: a call is checked against the inferred type, as against a written one. A declaration's type is therefore known from the declaration alone, for help, editor integration and the command line (11.2) alike.
- **Recursion.** A recursive call is not a use. A function that calls itself has its parameters' types inferred from the other uses in its body, and each recursive call is then checked against those types, as any other call is: an argument of it must conform to the parameter it is passed to, which says what the caller may pass and nothing of what the parameter is. The function is not generalized within its own body, so a recursive call passes its parameters' types as they are. Its return type is to be written, as before (6.1). Declarations that call one another through other declarations have their parameters annotated, every one of them in the cycle: a call that comes back to a declaration whose parameters' types are still being found is a type error (`E-TYPE-MISMATCH`) that names the cycle. A call of another declaration of the cycle is instantiated at the types it is given, as a call of any generic declaration is (4.4): only a declaration's calls of itself pass its parameters' types as they are, so `pong<U>(y: U, n: Number)` may call `ping<T>(x: T, n: Number)` with `y`, or with `1`.
- An annotation always wins over inference: a parameter that is annotated has that type, and its uses are checked against it.

Diagnostic rules on inference failure:

- If the type of an expression does not conform to the annotated type, it is a type error.
- If argument binding at a call does not satisfy the rules of 7.5, or an argument type does not conform, it is a type error.
- If multiple constraints conflict and cannot be unified into a single type, it is a type error.
- If a single final type cannot be determined, it is an inference failure error.

Examples of type inference:

- `n = 1` is inferred as `n: Number`.
- `ok = true` is inferred as `ok: Bool`.
- `names = ["a", "b"]` is inferred as `names: Array<String>`.
- `mixed = [1, "a"]` is inferred as `mixed: Array<Any>`.
- `empty = []` is inferred as `empty: Array<Any>` when there is no expected type.
- `user = {name: "alice", age: 20}` is inferred as `user: Record<name: String, age: Number>`.
- `envMap: Map<String, String> = {"APP_ENV": "prod", "REGION": "ap-northeast-1"}` is typed as `Map<String, String>` due to the expected type `Map<String, String>`.
- `hdrs = {"X-Api-Key": "secret"}` is inferred as `hdrs: Record<"X-Api-Key": String>` because there is no expected type.
- `bad: Map<String, Number> = {"a": "x"}` is a type error because the value `"x"` does not conform to `Number`.
- For `add(x: Number, y: Number) = x + y`, the call `add(1, 2)` is inferred to have result type `Number`.
- `identity(x) = x` is inferred as `identity<T>(x: T): T`: nothing in the body says what `x` is, so its type is a type parameter (Inference of parameter types, above).
- `inc(x) = x + 1` is inferred as `inc(x: Number): Number`, `shout(s) = to_upper(s)` as `shout(s: String): String`, and `count(xs) = size(xs)` as `count<T>(xs: Array<T>): Number`.
- For `inc(--x = 0) = x + 1`, the keyword parameter `x: Number` is inferred from the default value `0`, and `inc` is inferred as `inc: Function<Number>` (no positional parameters). The calls `inc()` and `inc(x = 5)` are both legal, with result type `Number`.
- Given `type Strings = Array<String>`, `xs: Strings = ["a"]` is treated as equivalent to `xs: Array<String>`.

### 4.4 Type Semantics

Type conformance relation:

"Conformance" in type checking is a binary relation defined as follows. When the type `T` of an expression conforms to the type `U` of a required position, that expression may be placed in a position requiring `U` (an argument, the right-hand side of an annotated declaration, a field value, a return value, etc.).

- Reflexivity: `T` conforms to `T`. Type identity is determined by structural identity after expanding `NamedType` (4.3) and reducing unions to canonical form (4.2).
- Top type: any `T` conforms to `Any`. `Any` is the only top type.
- Union introduction: a type `T` that is not a union conforms to `U1 | ... | Un` when `T` conforms to some `Ui`.
- Union elimination: `T1 | ... | Tm` conforms to `U` when every `Ti` conforms to `U`.
- Environments: `Environment` conforms to `Runnable`. An environment is a runnable with no run options (10.1), so it may be placed wherever a command execution needs a runnable. `Runnable` does not conform to `Environment`.
- Containers: `Array<T>` conforms to `Array<U>`, `Map<K, T>` to `Map<K, U>`, and `AsyncHandle<T>` to `AsyncHandle<U>`, when `T` conforms to `U` (covariance). The key types of the two maps are the same: no keyable type conforms to another (below), so a map is covariant in its values alone.
- Records: `Record<...>` conforms to `Record<...>` when the two have the same required fields and the same optional fields (4.2), and the type of each field conforms to the type of the same field in the other.
- Functions: `Function<T1, ..., Tn, R>` conforms to `Function<U1, ..., Un, S>` when each `Ui` conforms to `Ti` (contravariance in the parameters), and `R` conforms to `S` (covariance in the result), except that a result of `Void` conforms only to `Void` and nothing else conforms to `Void`: a function that returns no value cannot stand for one that returns one.
- No conformance relation exists for any pair of types other than the above.

The two union rules together give: `String` conforms to `String | Null`; `String | Null` conforms to `String | Null | Number`; `String | Null` conforms to `Any`; and `String | Null` does **not** conform to `String`. Moving from a union to one of its members is not a conformance step: it requires the runtime check of `cast` (15.8) or the type dispatch of `case` (6.4). The relation remains reflexive, transitive, and antisymmetric on canonical forms, and `Any` remains the only top type.

Variance:

- No value is ever changed (15.4): an array, a map, a record or a handle is read and never written. Reading a value at a wider type than it has is therefore always safe, and conformance is lifted into the contents of the type constructors that hold values. `Array<Number>` conforms to `Array<Any>`, `Array<String>` to `Array<String | Null>`, `Array<Environment>` to `Array<Runnable>`, and `Record<a: String>` to `Record<a: String | Null>`; the reverse of each does not.
- A record's fields are not widened or narrowed, only their types: a record with an extra field does not conform to one without it (no width subtyping), since its serialization (13.1) and its equality (6.2) would show the field the type does not have. Whether a field may be absent is part of the type, so `Record<a: String>` does not conform to `Record<a?: String>`, nor the reverse.
- A function that accepts more, or returns less, stands in for one that accepts less, or returns more: `Function<Any, String>` conforms to `Function<String, String>`, and `Function<Number, String>` to `Function<Number, String | Null>`.
- A type variable inside a function type follows the same variance where a call instantiates it (Polymorphic types, below). In an argument whose parameter type is a function type, a parameter of that function bounds the callee's type variable from above, since the function has to take every value the callee will pass it, and a result of that function determines its variable as any other argument position does. So for `for_each(xs, show)` with `xs: Array<String>` and `show: Function<Any, Void>`, `T` is `String`, which `show` takes, and the call is well-typed, as it is with a lambda `\(x: Any) -> ...` in place of `show`; with `show: Function<Number, Void>` it is a type error, whose diagnostic names what `for_each` passes and what `show` takes. Outside function types, an argument still determines its variables by matching its type: arguments that give one variable different types make it the one every other conforms to, when there is one (Polymorphic types, below), and `append(names, null)` with `names: Array<String>` is a type error and not an `Array<String | Null>`, since a union is inferred only where 4.3 says so.

The meaning of types is defined by the following rules.

- `Any` is the only top type that accepts values of all types (any type conforms to `Any`).
- An expression of type `Any` may be placed only in positions requiring `Any`. Moving from `Any` to a concrete type is done only by a runtime type check, in one of two forms: `cast` (15.8), which yields the value at the target type and fails when it is of some other kind, and the type dispatch of `case` (6.4), which tests instead of failing and narrows the scrutinee in the arm it selects. The two perform the same check (15.8) and differ only in what happens when it does not hold. No static implicit conversion is provided.
- Narrowing by `case` applies to a scrutinee of type `Any` exactly as it does to a union, with one difference that follows from `Any` having no members: an arm selected by the type head `M` narrows the scrutinee to `M`, and the `else` arm leaves it `Any`, because a type cannot be subtracted from `Any` and nothing is learned by a test that failed (6.4).
- `Null` is a value type representing the absence of a value and can be evaluated as an expression.
- `Void` is a type representing a computation result that returns no value, and must not be used as a value.
- `Null` and `Void` are not identified with each other. Placing `Void` in a position requiring `Null`, or vice versa, is a type mismatch.
- `Array<T>` denotes an array whose elements are uniformly `T`.
- An array with mixed element types is treated as `Array<Any>`.
- `Map<K, T>` is a built-in composite type denoting a dynamic associative array from keys of type `K` to values of type `T`. `K` must be **keyable**: `String`, `Number`, or a type parameter whose bound entails `keyable` (4.2). Any other key type -- `Any`, `Bool`, a union such as `Number | String`, an array or a record -- is a static error (`E-TYPE-BOUND`), and so is a type parameter used as a key without such a bound. `Map<T>`, with one type argument, is a syntax error.
- The keyable types are those whose order the language fixes and no instance can change (4.6): strings by Unicode code point and numbers by value, as `sort` orders them (15.4). A map therefore traverses its keys in the order `sort` puts them in, and no user `compare` runs inside a map operation. Two keys are one key exactly when `==` says they are equal; a number is exact (4.1), so `1` and `1.0` are one key.
- A key type is not refined (4.7): a refinement on it, written there or through an alias, is ill-formed (`E-TYPE-ILLFORMED`), since nothing would check it. The keys are checked where the map is built.
- Keys of any other type are held as an array of entries, `Array<Record<key: K, value: T>>`, or turned into strings first.
- `Record<...>` denotes a structure whose field set and field types are statically fixed.
- The division of roles is: `Map<K, T>` for structures whose key set may vary at runtime, and `Record<...>` for structures with a key set fixed by specification.
- `T1 | T2 | ...` denotes the values of any one member. A value of a union type carries no tag of its own: it is a value of exactly one member type at runtime, and which one is observed by the runtime type check of `cast` (15.8) or by `case` type dispatch (6.4).
- `AsyncHandle<T>` is a runtime handle managing the lifecycle of an asynchronous computation, and is resolved to `T` by `await`.
- Conformance between function types `Function<T1, T2, ..., R>` follows the conformance relation at the beginning of this section: the number of positional parameters must be the same, the parameters conform the other way round, and the results conform as they are (Variance, above).
- Parameter names, keyword parameters, and variadicity are not part of a function type. Because declared parameter information cannot be consulted when a function is applied after being passed around as a function value, binding is performed with positional arguments only, and all keyword parameters are completed with their default values (7.5). A function with a required keyword parameter has no such completion, and cannot be a function value (6.1).
- Because overloading is not permitted, multiple function types must not be assigned to a single function symbol at the same time.
- A `NamedType` is treated as equivalent to the type obtained after expanding the corresponding `TypeAliasDecl`.

Polymorphic types:

- A signature contains type variables when it belongs to a built-in symbol defined by this specification (core functions and functions of the built-in library; chapters 6 and 15), or to a declaration that declares type parameters (4.2), or to a name bound to a lambda that does (6.1), or to one whose parameters' inferred types have them (4.3). These are checked by one set of rules, given below.
- An `upper_id` in a type annotation that is not a type parameter in scope is a `NamedType`, resolved as a type alias reference; if there is no corresponding declaration (for the qualified form: no such namespace, or no public type alias of that name in the module it refers to), it is an undefined reference error.
- A signature containing type variables is treated as a type scheme, and is instantiated to concrete types independently for each call and then checked. Within a single call, type variables of the same name must be bound to the same concrete type.
- Instantiation is determined from the argument types and the contextual expected type. If a single concrete type cannot be determined, it is an inference failure error (4.3).
- An expected type determines nothing of a type variable it would make `Any`. Every type conforms to `Any`, so a position that requires it says nothing of what is placed there, and the variable is left to the arguments: in `to_json(largest([1, 2]))`, `largest<T: orderable>` is instantiated at `Number` by its argument, not at `Any` by the parameter of `to_json`, and in `ys: Array<Any> = sort([2, 1])` the result `Array<Number>` conforms to the annotation (Variance, above). Only where the arguments leave the variable undetermined does the expected type instantiate it, `Any` included.
- A type variable that only the parameter positions of function arguments bound (Variance, above) is the greatest type all of them take: arguments `Function<String | Number, Bool>` and `Function<String, Bool>` for two parameters `Function<T, Bool>` give `T = String`, and `Function<Number, Bool>` with `Function<String, Bool>` is a type error, since no type is taken by both. Where `T` occurs in the result type, an upper bound of `Any` alone determines nothing, so a precise result never becomes `Any` by default: the expected type determines it, or it is the ordinary inference failure. Where `T` does not occur in the result, it may be `Any`. A variable determined otherwise, by another argument or by the expected type, must conform to each such upper bound. That is checked once every argument has been seen, so the order of the arguments decides nothing here either.
- Instantiation does not depend on the order of the arguments. Where arguments outside function types give one variable different types, and one of them is a type every other conforms to, the variable is that one, as for the branches of one expression (4.3): `same<T>(a: T, b: T)` with `x: Number | Null` is instantiated at `Number | Null` by `same(x, 1)` and by `same(1, x)` alike, and `concat_array(names, anys)` with `anys: Array<Any>` is `Array<Any>` whichever argument comes first. Where no such type exists, it is a type error. An empty literal, `[]` or `{}`, says nothing of its elements, and is checked against the type the other arguments give its position, wherever it stands: `eq([], xs)` with `xs: Array<Number>` compares two lists of numbers. An argument whose own type comes from its position — a `cast` (15.8), or a `fail` (15.7) — is therefore checked once the other arguments and the expected type have determined the type variables of the position it sits in, and may stand in any argument position whose type they determine. Where nothing determines it, it remains an inference failure. This governs checking only: the arguments of a call are still evaluated from left to right (8.3).
- A type variable may occur inside a union anywhere a type variable may occur, a parameter position included. In a return type the union is built by substituting the instantiation (`find`, 15.4, is `Function<Array<T>, Function<T, Bool>, T | Null>`); in a parameter position it is matched like any other pattern, and the variable is determined by whichever position determines it — which, since instantiation does not depend on argument order, may be another parameter or the expected type. Where nothing determines it, the ordinary inference failure reports it.
- Matching an argument against a union pattern follows the rule above for unions on both sides: the members the two have in common are dropped, and a variable left facing a single member is bound to it. An argument that is not a union at all is matched once the other positions have made the pattern concrete. So for a signature `Function<T | Null, T, T>`, an argument of type `String | Null` binds `T` to `String` by the first route and an argument of type `String` by the second.
- A union in a parameter position that mentions no type variable is an ordinary ground type and is checked by conformance like any other.
- When the contextual expected type is used to instantiate a union return type, identical members of the expected type and of the signature's union are removed from both; if exactly one member remains on each side and the signature's is a type variable, it is bound to the other (`T | Null` against an expected `String | Null` binds `T` to `String`). In every other case the expected type contributes no binding, and the instantiation must come from the arguments or it is an inference failure error.
- When a polymorphic function is referenced as a function value in a position other than a call (binding to a variable, passing as an argument, etc.), the type variables must be uniquely instantiable from the expected type at the reference position. A function value has no type variables of its own, so the whole of its type — parameters and result alike — has to be determined there. If instantiation is not possible, it is a type error. Example: `m: Function<Array<Number>, Function<Number, Number>, Array<Number>> = map` can be instantiated via the expected-type annotation, but `m = map` without an annotation is an inference failure error.
- A reference whose expected type is not fully determined is written as a lambda instead, which requires only its parameter types: the body is then a call, and a call instantiates from its arguments. So where `map(xss, reverse)` has no type to instantiate `reverse` at — `map`'s result variable being fixed by nothing — `map(xss, \(xs) -> reverse(xs))` is well-typed, and the result type flows out of the lambda rather than being demanded by it. The two forms are not interchangeable in general: a value reference also loses the declaration parameter information a call keeps (7.5), so keyword arguments and default completion are available in the second and not in the first. An implementation must not silently rewrite one into the other.
- Implementations may realize polymorphism by any internal mechanism, but must satisfy the observable type-checking results above.

Bounds (4.2):

- A type **satisfies** a named bound when it has the property the bound names (6.2, 15.4, 6.6), a type bound `B` when it conforms to `B`, and a class bound when it has an instance of the class in effect there (4.6). A type parameter in scope satisfies what its bound entails (below).
- Wherever a signature is instantiated — at a call, and at a reference as a function value alike — the type each bounded variable is instantiated to must satisfy its bound. A violation is a static error (`E-TYPE-BOUND`), whose diagnostic names the function, the variable, the bound and the type. A type alias with bounded parameters is held to them where it is applied to type arguments.
- The same predicates govern the operations that have no signature: `==` / `!=` (6.2) and a `case` value head (6.4) need `comparable`, and interpolation (6.6) needs `stringifiable`. A violation of these is `E-TYPE-BOUND` as well.
- Built-in functions state their conditions as bounds in their signatures, written `sort<T: orderable>: Function<Array<T>, Array<T>>` (15.1). `cast` (15.8) is not among them, since its target has to be a concrete data type at run time. A type parameter never is, bounded or not, so that condition is well-formedness (`E-TYPE-ILLFORMED`) rather than a bound.

Entailment:

- A bound **entails** a named bound, or a class, when every type it admits satisfies it.
- A class entails itself, its superclass (4.6), and what its superclass entails: `<T: ord>` for `class ord<T: comparable>` entails `ord` and `comparable`. Nothing else entails a class.
- `orderable` entails `comparable`, as well as itself: it is a class whose superclass is `comparable` (4.6). It does not entail `stringifiable`, since a type ordered by its instance need not be one. `comparable` and `stringifiable` entail only themselves.
- `keyable` entails itself, `comparable`, `orderable` and `stringifiable`: `String` and `Number`, the types it admits, satisfy all four. A type parameter bounded by it is ordered as those types are, by the language and not by an instance.
- A bound joined with `+` entails what any of its parts entails, and a bound entails one joined with `+` when it entails each part.
- A part of a joined bound that is written twice, or that another part entails (`orderable + comparable`), adds nothing. It is not an error, and is reported as the advisory `W-BOUND-REDUNDANT` (14.2).
- A type bound `B` entails a named bound that `B` itself satisfies, except that `Any` entails nothing: every type conforms to `Any`. So `<T: Number | String>` entails `comparable` and `stringifiable`, but not `orderable`, since the union admits itself and a union is not orderable.

Type parameters within the body of their declaration (rigidity):

- Within the body of a declaration that declares type parameters, each type parameter is an opaque type, distinct from every other type including every other type parameter. It conforms to itself, to `Any`, and, when it has a type bound `B`, to whatever `B` conforms to.
- It satisfies a named bound exactly when its own bound entails it (4.4, bounds). An unbounded type parameter is therefore not a comparable type (6.2), not ordered (15.4), and not stringifiable (6.6); `<T: comparable>` can be compared with `==`, `<T: stringifiable>` interpolated, `<T: orderable>` sorted and compared, and `<T: orderable + stringifiable>` all of these. No bound makes it a legal target of `cast` (15.8) or a legal `case` type head (6.4), being neither a union nor `Any`.
- A value of an unbounded type parameter's type can be bound, passed, returned, placed in an `Array` / `Map` / `Record`, and serialized through `Any` — and nothing else. A body that needs an operation beyond what a bound gives takes the operation as an argument (`Function<T, Number>` as a sort key, `Function<T, T, Bool>` as an equality).
- A bounded type parameter is still distinct from its bound: `<T: Number>` may be passed where `Number` is required, but `x + 1` is a `Number` and not a `T`.
- A type parameter is opaque only inside the body. At a call site it is instantiated to a concrete type, and the result is that concrete type.
- This rule has no counterpart for built-in symbols, which have no body in this specification.

### 4.5 Serializable and Non-serializable Types

- Directly serializable
  - `Any`, `Number`, `String`, `Bool`, `Null`
  - `Array<T>`, `Map<K, T>` and `Record<field1: T1, field2: T2, ...>` whose element, value and field types are directly serializable
  - `T1 | T2 | ...` whose members are all directly serializable
- Not directly serializable
  - `Void`, `Environment`, `Runnable`
  - `AsyncHandle<T>`
  - `Function<T1, T2, ..., R>`
- A composite type or a union that holds a type that is not directly serializable is serialized all the same, part by part (13.1). A union value serializes as the member it actually is, so `Environment | Null` writes `null` or the tagged metadata of the environment. Every union member is a data type (4.2), and `Environment` and `Runnable` are the only data types that are not directly serializable.
- Function values are converted to reference metadata (`FunctionRef`; 13.2) in execution records and external output.
- Likewise, `Void`, `Environment` and `Runnable` are converted to a tagged metadata representation (13.1) in external output. Restoration by deserialization is not guaranteed for either (the round-trip rules of 13.1).

### 4.6 Classes and Instances

```ebnf
ClassDecl     = "class" lower_id "<" TypeParam ">" "{" { ClassMethod decl_end } "}" .
ClassMethod   = lower_id ( "(" [ MethodParam { "," MethodParam } ] ")" ":" Type | ":" Type ) [ "=" Expression ] .
MethodParam   = lower_id ":" Type .
InstanceDecl  = "instance" [ TypeParams ] ClassName "<" Type ">" "{" { Declaration decl_end } "}" .
ClassName     = [ lower_id "." ] lower_id .
```

A class names the types that have certain operations, its **methods**, and an instance gives a type those operations. A class is used as a bound (4.2): `<T: ord>` admits the types with an instance of `ord`, and lets the body call the methods of `ord` on a `T`.

```lask
type Version = Record<major: Number, minor: Number>

class ord<T: comparable> {
  compare(a: T, b: T): Number
  lt(a: T, b: T): Bool = compare(a, b) < 0
}

instance ord<Version> {
  compare(a, b) = if (a.major != b.major) { a.major - b.major } else { a.minor - b.minor }
}

smaller<T: ord>(a: T, b: T): T = if (lt(a, b)) { a } else { b }
```

Classes:

- A `ClassDecl` declares a class over one type parameter. Its name is a `lower_id`, written where a bound is (4.2), bare or qualified by a namespace (`<T: m.ord>`). It is not a value: written as an expression, it is a type error (`E-TYPE-MISMATCH`). It must not be the name of a named bound, which a bound would read first (`E-NAME-DUPLICATE`).
- The name of a class and the name of each of its methods are names of the module, in the namespace of values (5): each is a public symbol unless the class is marked `internal`, which makes its methods internal with it; each is imported, re-exported and renamed as a function is; and each collides, as a duplicate definition (`E-NAME-DUPLICATE`), with any other name of the module in that namespace, a method of another class included.
- The bound of the type parameter, when it has one, is the class's **superclass**: a named bound or another class. An instance is then only for a type that satisfies it, and a type parameter bounded by the class has what the superclass gives as well (entailment, 4.4). A type bound there is ill-formed (`E-TYPE-ILLFORMED`), and so is a class that is its own superclass, directly or through others.
- A `ClassMethod` is a signature written in full: each parameter positional and annotated, and the return type. Anything else is ill-formed (`E-TYPE-ILLFORMED`).
- A method may be written as a value is declared, `m: Function<T, R>`: it is then the method whose parameters are those of the function type and whose result is its result, `m(a: T): R`. The type is written as a `Function` type, not through an alias, since it is what gives the method its parameters; any other type is ill-formed (`E-TYPE-ILLFORMED`), so a method is a function in either form. The method is a function of the module whose type parameter is the class's, bounded by the class: `compare` above is `compare<T: ord>(a: T, b: T): Number`. A call of it at a type calls the method of that type's instance. The signature mentions the class's type parameter, in a parameter or the result: a method that does not has nothing at a call to say which instance it means (`E-TYPE-ILLFORMED`).
- A method may have a **default** body, after `=`, which an instance that does not define the method takes. It is checked as the body of a declaration with the class's type parameter bounded by the class: the parameter is opaque (4.4), and the body may call the methods of the class, and of its superclasses, on it.
- The default of a method written as a value is a function value of its type: `modify: Function<T, T> = destroy >> deploy` is `modify(a: T): T = (destroy >> deploy)(a)`, and a lambda with as many positional parameters and nothing annotated, `\(a) -> e`, is the body `e` with its parameters, so that `m: Function<T, T> = \(a) -> e` and `m(a: T): T = e` are one method.

  ```lask
  class resource<T> {
    deploy(a: T): T
    destroy: Function<T, T>
    modify: Function<T, T> = destroy >> deploy
  }
  ```

Instances:

- An `InstanceDecl` declares that a type has an instance of a class, and defines its methods: `instance ord<Version> { ... }`. The class is written as in a bound. The type is any type other than `Any` and `Void` that mentions no type parameter but those of the instance (`E-TYPE-ILLFORMED`); an instance with type parameters is parametric (below).
- An instance is for a type, not for the name it is written with: a type alias is expanded (4.3), so `Version` above and any other alias of `Record<major: Number, minor: Number>` name the one type with the one instance.
- A method of an instance is a `FunctionDecl` named after a method of the class, with no type parameters and no `WithinClause` (`E-TYPE-ILLFORMED`), and with the positional parameters of the signature, as many as it has (`E-TYPE-ARITY`).
- It may instead be written as a `ValueDecl`, `m = e` or `m: Function<A, R> = e`, with no `!!` marker and no `WithinClause`, and with no annotation other than a `Function` type (`E-TYPE-ILLFORMED`). It is the method a default written as a value is (above): `e` applied to the parameters of the signature, or the body of a lambda that takes them. `up = inc >> inc` and `up = \(a) -> a + 1` define `up` as `up(a) = (inc >> inc)(a)` and `up(a) = a + 1` do. Its types are those of the signature with the instance's type put in for the class's type parameter: a parameter or a return type written without an annotation takes them, and one written with an annotation must give them exactly (`E-TYPE-MISMATCH`). It is covered by the module constraint of the module it is in (5, 10.11).
- A name that is not a method of the class is undefined (`E-NAME-UNDEFINED`); a method defined twice is a duplicate definition (`E-NAME-DUPLICATE`); a method with no default that the instance does not define is `E-TYPE-INSTANCE`.
- The type must satisfy the superclass: a named bound by what the type is, and a class by an instance of it in effect where the instance is declared. Otherwise it is `E-TYPE-INSTANCE`.
- A program has at most one instance of a class for a type. A second, wherever it is declared, is a duplicate definition (`E-NAME-DUPLICATE`), so which instance a use means never depends on where the use is.
- An instance is declared in the module that declares the class, or in a module of the project; a module of a dependency (11.5) cannot declare one for a class of another module (`E-TYPE-INSTANCE`). Two dependencies therefore never bring the same instance between them, which no one who imports both could repair.
- A program has at most one instance of a class for a type, a type that a parametric instance is for included: two instances of a class whose types have one in common are a duplicate definition (`E-NAME-DUPLICATE`), however much one of them says more than the other.
- An instance has no name. It is not imported or exported, and takes no visibility marker. It is **in effect** in the module it is declared in and in every module that imports that module, directly or not.

The built-in classes:

- The named bounds (4.2) are classes of the language. `comparable`, `stringifiable` and `keyable` are **closed**: their instances are the types 6.2 and 6.6 make comparable and stringifiable, and `String` and `Number` for `keyable` (4.4), and an instance declared for any of them is `E-TYPE-INSTANCE`. Equality, interpolation and the keys of a map therefore mean the same for every type.
- `orderable` is **open**. It is the class

  ```lask fragment
  class orderable<T: comparable> {
    compare(a: T, b: T): Number
  }
  ```

  whose instances for `Number` and `String` are the language's own (15.4): declaring one of those is a duplicate definition (`E-NAME-DUPLICATE`). An instance for another type gives it an order, by `compare`, which `sort`, `sort_by`, `compare` and the ordering operators (6.2) use for it. Its module is no module of the program, so such an instance is declared in the project (above).

  ```lask
  type Version = Record<major: Number, minor: Number>

  instance orderable<Version> {
    compare(a, b) = if (a.major != b.major) { a.major - b.major } else { a.minor - b.minor }
  }

  latest(vs: Array<Version>): Version = last(sort(vs))
  ```

- A type parameter of a local function (6.1) bounded by `orderable` is ordered as `Number` and `String` are, the local function being instantiated where it is called and not specialized: a call of it at a type ordered by an instance is `E-TYPE-BOUND`.

Parametric instances:

- An instance that declares type parameters, after `instance` as a declaration does (4.2), is an instance for each type its type matches, each type parameter standing for the part of the type in its place. Each part has to satisfy the bound of the type parameter it stands for, which may be a class: the instance is then for those types alone.

  ```lask
  instance<T: orderable> orderable<Array<T>> {
    compare(a, b) = do {
      n = min(size(a), size(b))
      diffs = filter(map(range(0, n), \(i) -> compare(a[i], b[i])), \(d) -> d != 0)
      is_empty(diffs) ? size(a) - size(b) : first(diffs)
    }
  }

  ordered(): Bool = [1, 2] < [1, 3]
  ```

  Arrays of an orderable type are then orderable, by the element first, so are arrays of those, and so on; an array of `Bool` is not.
- Every type parameter appears in the instance's type, which is more than a type parameter, and none of them is a member of a union in it, since a type is matched part by part. Anything else is ill-formed (`E-TYPE-ILLFORMED`). A part a type parameter stands for is smaller than the type, so looking for an instance always ends.
- Within its methods the type parameters are opaque as a declaration's are (4.4), with what their bounds give. A method that calls a method of its class at a type that grows with each call, so that the types it would be specialized at have no end, is a type error (`E-TYPE-BOUND`).
- The superclass is checked as for any instance, a type parameter satisfying it by its bound: `orderable<Array<T>>` needs `T` bounded by `comparable` or a bound that entails it, which `orderable` does.

Using a class:

- A type satisfies a class bound (4.4) when it has an instance of the class in effect where the bound is checked, or when it is a type parameter whose bound entails the class. The instance is found by the type exactly, after alias expansion and reduction of unions to canonical form (4.2), or by the type matching that of a parametric instance: conformance takes no part, so `Number | String` and `Number` are distinct types, and an instance for `Array<Number>` is not one for `Array<Any>`.
- A class bound is written on a type parameter of a top-level declaration: a function declaration, a binding of a lambda (6.1), or a type alias. A lambda bound by a block, or a function declared in one (6.5), takes no class bound (`E-TYPE-ILLFORMED`); a class bound is resolved where the declaration is instantiated at concrete types, which a local function, being a value of the body it is in, never is. A type parameter with a class bound appears in a parameter or the result of the declaration, so that a call can determine it, from its arguments or from the type expected of it (`E-TYPE-ILLFORMED`).
- Which instance a call uses is decided statically, by the type its type parameter is instantiated at (4.4). The value's own content plays no part, and `Any`, having no instances, satisfies no class bound.
- A declaration generic over a class behaves as if written again for each type it is instantiated at, with the methods of that type's instances in place of its class's: so it is checked against the access constraints that cover it (10.11) at each of those types, and a recursive call of it stays at the types it was called with (4.3).
- The CLI instantiates a class-bounded type parameter from the values it decodes (11.2).

### 4.7 Refinement Types

A **refinement type** is a type with a condition on its values, written `Type where Expression`, or `Type where!! Expression`. The expression is the **predicate**, in which `it` names the value. It is checked as a contract when a value crosses into the type. Written with `where`, it is **proved**: every crossing into it in the program must be proven to satisfy it. Written with `where!!`, it is **assumed**: the author vouches for it, and its values are taken to satisfy it whether or not a crossing is proven.

```ebnf
RefinedType = Type [ "where" [ "!!" ] Expression ] .
```

```lask
type Port     = Number where it >= 1 && it <= 65535 && floor(it) == it
type NonEmpty = String where length(it) > 0
type Replicas = Number where it > 0

deploy(--replicas: Replicas = 1, --port: Port = 8080): String = "#{replicas} replicas on #{port}"

// The predicate may read the parameters declared before it.
window(xs: Array<String>, start: Number where it >= 0 && it <= size(xs)): Array<String> = drop(xs, start)

// A result may be refined, in terms of the parameters.
bounded(x: Number, lo: Number, hi: Number where it >= lo): Number where it >= lo && it <= hi = clamp(x, lo, hi)

ports: Array<Port> = [80, 443]   // refined parts are nested through an alias

// Assumed: the author vouches for it, and the prover takes it as known.
type Digest = String where!! length(it) == 64 && regex_test(it, "^[0-9a-f]+$")
```

Where it is written:

- A `RefinedType` is the outermost type of an annotation — of a `ValueDecl` and the result of a `FunctionDecl` (5), of a positional or keyword parameter (6.1), and of a `BindStmt` and the result of a `FunctionStmt` (6.5) — and the right-hand side of a `TypeAliasDecl` (4.2). Nowhere else: `Array<Number where it > 0>` is not written, since the `>` of a comparison and the one closing the type arguments would clash. A refined part of a type is written through an alias, `Array<Pos>` with `type Pos = Number where it > 0`.
- `where` refines the whole type before it: `Number | Null where it != 0` refines the union. A refined member of a union is written through an alias, `Pos | Null`.
- `where!!` is `where` followed by the `!!` token (6.10), and is written wherever `where` is. What this section says of `where` holds of `where!!` unless it says otherwise. Since `!!` is one token, a predicate that begins with a double negation is written `where !(!x)`: `where !!x` is the assumed refinement `x`.
- `where` is a contextual keyword (3.3): it is read as one only after the type of such an annotation, where no identifier can follow, and remains usable as an identifier everywhere else.
- The predicate is an expression, and ends where an expression ends: at a `)`, a `,`, a `=`, a `within` (5) or the end of the line. A newline before a line-leading `where` or `where!!`, and after a line-final `where` or `where!!`, continues the refinement (6.5), so a long predicate may begin a line of its own and continue over more by the continuation rules:

```lask
type Config = Record<kind: String, path: String>
  where it.kind == "file"
    && length(it.path) > 0
```

- A variadic parameter and the result of a lambda (6.1) take no `where`. The element type of a variadic parameter may still name a refined alias, `...ports: Array<Port>`, and is checked as its contract says (below); so may a `case` type head (6.4). A bound (4.2) that names a refined alias bounds by the type it refines, and checks nothing.
- The signature of a method (4.6) is not refined: one written with a refined parameter is `E-TYPE-REFINEMENT`, and the method of an instance refines its own parameters, as a function declaration does. Nor is a function value: a `ValueDecl` that binds a lambda and writes a refined type is `E-TYPE-REFINEMENT`, and its parameters and result are refined instead.

The predicate:

- A predicate is pure and cheap to decide, and is written in a fragment a prover can later take: literals, and array and record literals and interpolated strings (6.6) of the fragment; `it`; the parameters declared before it, for a parameter, and every parameter, for a result; a field of a record, `e.f` or `e["f"]` (6.8); `+ - * /`; the comparisons `== != < <= > >=`; `&& || !`; unary `-`; `? :`, and an `if` with an `else` whose branches are each one expression (6.4); `|>` and `<|` (6.2) into the name of one of the built-ins below; and calls, with positional arguments in the fragment, of the built-ins `length`, `size`, `is_empty`, `floor`, `ceil`, `abs`, `min`, `max`, `clamp`, `is_integer`, `mod`, `contains`, `starts_with` and `ends_with` (15.2, 15.3, 15.4), of `contains_array` whose array is a literal array, and of `regex_test` and `regex_full_test` whose pattern is a string literal. Anything else — a name of the module, an index of an array or a map, a block of more than one expression, another operator or function — is `E-TYPE-REFINEMENT`, as is a call of one of those names when a declaration of the program takes it (15.1).
- The predicate has type `Bool`, with `it` of the type it refines; it is type-checked as an expression is (`E-TYPE-MISMATCH`).
- `it` is a keyword inside a predicate only: there it names the value, and a binding named `it`, a parameter included, is not visible. Elsewhere `it` is an ordinary identifier.
- A predicate in a type alias reads only `it`. The predicates of an alias are checked where it is declared, whether or not a type refers to it.

Meaning:

- A refinement type is the type it refines: `Port` is `Number` for conformance (4.4), inference and every other rule of this chapter, and `Port` conforms to `Number` and `Number` to `Port`. What the predicate says is a **contract**, checked at run time where a value crosses into the type, in either mode. Each crossing in the program is also put to a prover (below). A proved predicate holds only of what is shown to hold it, as a constraint of `within` does (10.11): a crossing the prover does not prove is an error. An assumed predicate is the author's word, as `!!` marks a value the author vouches is secret (6.10): it is known of every value of the type, and the prover only advises of a crossing it refutes.
- The contract of a type is the predicate written on it and those of the refined aliases it names: of each element of an `Array`, each value of a `Map`, each field of a `Record` that is present, and the member of a union the value is of. A value of a union satisfies the contract when it is of a member whose contract it satisfies. A `Function` or an `AsyncHandle` type checks nothing of what it describes: a function checks its own parameters and result.
- A contract may hold predicates of both modes, and each is held as its own `where` says: in `Array<Port> where!! size(it) > 0`, with `Port` proved, the size is assumed and each element is proved, so a crossing must prove every element a `Port` and only advises when the array is shown empty. An alias of a proved type named in an assumed one stays proved, and one of an assumed type in a proved one stays assumed.

| Where | Check |
|---|---|
| binding a parameter | at the call, once every parameter is bound, keyword defaults included (8.3) |
| the result of a function, an annotated value or binding | once it has its value |
| an argument of `run` / `eval` on the command line | before anything runs: `E-CLI-USAGE` (11.2) |
| `cast` (15.8) at a refined type | the annotation that gives `cast` its target checks the predicate too |
| a `case` type head that names a refined alias (6.4) | the arm is taken only when the predicate holds |

- A value that breaks a contract is the runtime error `E-RUNTIME-REFINEMENT`, which `try` catches as any other (6.9). Its message names the predicate as written, the value, as a string literal writes a string, as interpolation writes another scalar (6.6) and as JSON anything else (15.8), cut short and masked as every diagnostic is (12.8), and what was checked: the parameter or the result of a function, named as it is declared, a function declared in a block (6.5) included, or the value, and the position inside it, `the value of 'ports' at [1] is 0, which does not satisfy 'it >= 1 && ...'`. When the predicate broken is the one a type alias declares, the message names the alias too, `the argument --port is 0, which is not a Port (it does not satisfy 'it >= 1 && ...')`, after the article it is read with: `an Email`, `a User`, and, for a single capital letter or an acronym, read by the names of its letters, `an R`, `an SSHKey`, `a URL`; a predicate an alias takes from another alias it refines is named by that one. The value of a parameter marked `!!` (6.10) is not shown.
- A predicate that fails, as a division by zero does, fails the check with its own error.
- A constant that only computes (10.11) and breaks the contract it is held to is a static error (`E-TYPE-REFINEMENT`) when the predicate it breaks is proved, and the advisory `W-REFINEMENT-REFUTED` (14.2) when it is assumed: an annotated value or a result, the argument of a call of a declared function, `deploy(replicas = 0)`, and the default of a refined keyword parameter. A predicate that reads a parameter is checked statically when what the call gives that parameter is static as well. Anything else is left to the check at run time, and to the prover.
- Help (11.6), hover and listings show a refined type with its predicates as written, each after its `where` or `where!!`, and a refined alias by its name before them: `--port : Port (Number where it >= 1 && it <= 65535 && floor(it) == it) = 8080`.

Proof:

```lask fragment
type Port = Number where it >= 1 && it <= 65535 && floor(it) == it

serve(port: Port): String = "on #{port}"

a(n: Number): String = n >= 1 && n <= 100 && floor(n) == n ? serve(n) : "no"   // proven
b(n: Number): String = serve(n)          // E-TYPE-REFINEMENT-UNPROVEN: it does not when n is 0
c(n: Port): String = serve(0 - n)        // E-TYPE-REFINEMENT: never a port

type Listen = Number where!! it >= 1 && it <= 65535 && floor(it) == it

listen(port: Listen): String = "on #{port}"

d(n: Number): String = listen(n)         // not proven, and assumed: nothing is reported
e(n: Listen): String = serve(n)          // proven: a Listen is taken to satisfy its predicate
f(n: Listen): String = listen(0 - n)     // W-REFINEMENT-REFUTED: never a port
```

- A **crossing** is where a value is held to a contract: the value of an annotated declaration or binding, the result of a function, and an argument of a call of a declared function, a refined keyword parameter left to its default included, and each argument a variadic parameter collects, as the element of it at its position. What enters from outside the program is not: an argument on the command line (11.2), a `cast` (15.8), wherever it is written — the value itself, an argument, or an element or a field of an array or record literal — and so what `from_json` and `decode` read, which reaches a type through it, and a `case` type head (6.4). Each is the program's own word that the value is checked when it runs, and no proof is asked of it in either mode.
- At each crossing, the prover asks whether the contract holds whenever the crossing is reached. What it knows there is what holds of every way it is reached: the conditions of the `?:`, `if`, `&&` and `||` that lead to it; that what was evaluated before it in its block did not fail; the contracts of the parameters in scope, of the values and bindings checked before it, and of the results of the declared functions called, an assumed contract among them whether or not its crossing was proven; and what is computed of these by literals, interpolated strings (6.6), fields of records, `+ - * /`, the comparisons, `&& || !`, `?:` and the built-ins `length`, `size`, `is_empty`, `floor`, `ceil`, `abs`, `is_integer`, `mod`, `min`, `max`, `clamp`, `add`, `sub`, `mul`, `div`, `contains`, `starts_with`, `ends_with`, `contains_array` of a literal array, `regex_test` and `regex_full_test` of a literal pattern, `index_of`, `replace`, `substring`, `trim`, `join`, `to_lower`, `to_upper`, `repeat`, `pad_start`, `pad_end`, `split`, `range`, `take`, `drop`, `slice`, `reverse` and `concat_array`, as below. Of any other value it knows nothing but its type.
- Numbers are exact (4.1), and so is what the prover reasons with: `+ - *` are exact within the range of `Number`, with a result beyond it failing and one below its least magnitude being `0`. To prove or refute, it knows of that range at first only that its largest magnitude is above `1e15` and its least below `1e-15`, which is true of the range and keeps its work off numbers of hundreds of digits; what holds of every such range holds of the range itself. What it neither proves nor refutes so, as `abs(a + b) <= abs(a) + abs(b)` of `a` and `b` up to `1e20` in magnitude, whose sum is above `1e15`, it tries again with the range itself, within a smaller bound, and so again of whole numbers alone, as it does loosely. The values it shows (below) break the contract in the range itself. A sum, a difference and a product of whole numbers are known to be whole. `mod(a, b)` is known to be `0` or of the sign of `b` and below it in magnitude, whole when `a` and `b` are, and, when `b` is a literal, to be `a - b * floor(a / b)`. `/` is known not to divide by zero, to keep the sign of the quotient or give `0`, to give `0` of `0`, and, since rounding keeps `1` and the order of numbers, to give one no larger than `1` in magnitude of a dividend no larger than the divisor, and one no smaller of one no smaller; of a literal divisor whose digits are a product of twos and fives it is the quotient itself, and of any other literal divisor the quotient within half a unit of its 34th significant digit, or `0`. `length` counts code points as 15.3 does. A size and a length are below `1e15`: no array or string held in memory comes near it. Of the string built-ins (15.3): `index_of` and `replace` are known as they are; `substring` is a part of its string, and of whole endpoints the very part; `trim` is a part of its string, and so is each element of `split`; `to_lower` and `to_upper` are empty, and hold a line break (`\n` or `\r`), when their string does; `repeat`, `pad_start` and `pad_end` hold a line break only when a string given them does, a literal one repeated or padded with is known to be repeated, and its characters to fill the pad. `join` of an array written out is its elements with the separator between them; of any other, empty when the array is, the same string of the same array and separator, and holding a line break only when the separator or an element does, of an element known only what every element is known to satisfy. Of the array built-ins (15.4): `range` of whole bounds is as long as they are apart, and its elements, also where an iteration over it takes them, are the whole numbers from the first up to the second; `take`, `drop` and `slice` of whole numbers are as long as 15.4 gives, and of any other no longer than their array; `reverse` is as long as its array, and `concat_array` as both together; and the elements of each are elements of the arrays given it. An interpolated string is its parts joined: a string as it is, a boolean or `null` as it is written, a whole number as its digits, after a minus sign when it is negative, and any other number as a text of at least one character. That a joined string begins with, ends with or contains a literal is known part by part: the literal lies within one part, or across the end of one and the start of the parts after it. A pattern of `regex_test` is the strings it matches in, and one of `regex_full_test` the strings it matches the whole of, read as 15.3 reads it, when its only anchors are a `^` that begins an alternative of the whole pattern and a `$` that ends one, its only named classes `[:digit:]` and `[:xdigit:]`, and no bracket expression in it holds a backslash; of any other pattern it is known only that it gives one answer of one string. The order of strings is not known.
- The contract of a part of a value, an element of an array or a field of a record, is known of what is written out as an array or a record literal, of a value checked against the same contract before, or against one that refines its type (`Array<Pos> where size(it) > 0` is known of every element to satisfy that of `Pos`), and of an array built as below; the contract of any other part is not proven. An element of an array whose elements are known to satisfy a contract satisfies it where it is taken out: by indexing, and as the parameter of a lambda given to `map`, `filter`, `for_each`, `sort_by`, `find`, `any`, `flat_map` or `reduce` (and so in the body of a `for` over it); so does a value of a map by indexing. An array that `map` builds with a lambda, and so a `for`, is as long as the one it iterates and each of its elements is what the body gives for one of that one's; one that `filter` builds is no longer, and each of its elements is one of that one's for which the body is true; one that `sort_by` builds is as long, and of the same elements. A contract of every element holds of an empty array, so such an array is refuted only when it cannot be empty. The fields of a record are known as its type gives them, a field that may be absent excepted, and a value a `case` type head narrows (6.4) is the value it was, so the arm of a refined head knows its predicate of it. `fail` (15.7) does not return, so what follows an `if` whose branch fails is reached only when its condition does not hold. What `reduce` gives satisfies a contract, too, when the initial value does and the function gives a value that does of any value that does and any element, as every element is known to be, an element of a `range` a whole number within its bounds: by induction over the elements, it holds after each.
- A crossing is then one of three, and what is reported of it depends on the mode of the predicate:
  - **proven**: the contract holds whenever it is reached. Nothing is reported, in either mode.
  - **refuted**: the contract holds on no way it is reached, so the check at run time fails wherever it runs. Of a proved predicate it is a static error, `E-TYPE-REFINEMENT`; of an assumed one, the advisory `W-REFINEMENT-REFUTED` (14.2), `<what> can never satisfy '<predicate>': the check at run time fails on every way it is reached`, and evaluation proceeds. Of a contract of more than one predicate, those named are the ones that hold on no way the crossing is reached, each alone, or all of them when none does alone; and when the prover finds values of the locals in scope at which the crossing is reached, chosen and checked as below, the message ends by giving them, `, as when v.major is 0`. Neither is reported where a constant already breaks it (above).
  - otherwise **not proven**: the prover neither proves nor refutes it: the contract may break on some ways the crossing is reached and not on others, what the crossing needs cannot be stated in what the prover knows, or the prover gave up at its bound (below). Of a proved predicate it is a static error, `E-TYPE-REFINEMENT-UNPROVEN`, `<what> is not proven to satisfy '<predicate>'`; of an assumed one nothing is reported. The error ends ` within the limit of the prover` when the prover gave up at its bound, and otherwise, when the prover finds values of the locals in scope at which the crossing is reached and the contract breaks whatever it does not know (the text of a number, the result of a function called), it ends by giving them, `: it does not when n is 0`; a quotient is taken there to be what `/` gives of its operands (6.2) and a remainder what `mod` gives (15.2), and the values are those shown, so that each value it gives breaks the check when it runs. Values that break the check only by a quotient other than the one `/` gives, as `1` and `2` of `a / b * b >= 1`, at which division is exact, are not shown: what `/` gives at them is then known, and values looked for again, a few times at most, so that `1` and `3` are found, whose quotient is rounded. Values that break it only as a sum, a difference or a product below the least magnitude is `0` are long near most numbers (`-1` and `-1` less `4e-324`), and are looked for near the least magnitude too, where they are short: `5e-324`, `8e-324` and `-7e-324` of `start + d < end + d`. Where none are found so, values are looked for again in the range itself, told that a quotient of a divisor not a literal is within half a unit of its 34th significant digit of the quotient itself, as of a literal divisor, and first within a tenth of that, as just below a power of ten: `a / b < 1` of whole `a < b` breaks when `a` is `2e34` and `b` is `2e34 + 1`, whose quotient rounds to `1`. A number is shown as briefly as one it finds (0, then as few significant digits, then as few decimal places, as it can), and one that stays longer than 40 digits is shown cut in the middle, with the count of its digits.
- A crossing that holds predicates of both modes is decided for each mode: the proved ones are proven or reported as above, and the assumed ones are only refuted or not.
- A crossing of an array or a record written out as a literal is a crossing of each element and field, named by where it is as the check at run time names it: `the result of f at [1]`, `at port`.
- The check at run time stays at every crossing, proven or not and in either mode: what the prover shows is what the checker reports, not what evaluation relies on. A value that breaks an assumed predicate is `E-RUNTIME-REFINEMENT` as one that breaks a proved one is.
- The prover is Z3, linked into `lask` at a version each release fixes, and bounded by Z3's count of the work it does rather than by time: the same program gets the same answers on every machine. A crossing the prover cannot decide within the bound is not proven. Before giving up, it asks again of less than all it knows, so that what it proves or refutes so holds of the crossing itself: of the whole numbers alone, the numbers it knows to be whole taken as integers and what is known of the rest of the crossing left out, since Z3 proves of integers alone what it does not of numbers of both kinds, as the parity of a product; of only what shares a value with the contract, so that a parameter the contract does not read, whose facts can only hold alongside, does not keep it from being decided; and of the text of a whole number, its shape alone, a minus sign when it is negative and digits, and not which digits, since Z3 decides a pattern of a string joined from such texts so and often not with the digits. It refutes so only a crossing that all it knows shows to be reached. A contract that is a conjunction, as `length(it) > 0 && !starts_with(it, "-")`, it proves too when it proves each of its conjuncts alone, each asked as above, since Z3 decides a few predicates of strings one by one where it gives up on all of them at once.

## 5. Declarations and Modules

This chapter defines modules, declarations, public symbols, and imports.

```ebnf
Module        = { TopLevelDecl } .
TopLevelDecl  = ( ImportDecl | ExportDecl | ModuleWithin
                | InstanceDecl
                | [ Visibility ] ( CommandDecl | TypeAliasDecl | AccessDecl | ClassDecl | Declaration ) ) decl_end .
decl_end      = newline | ";" .
Visibility    = "export" | "internal" .
TypeAliasDecl = "type" upper_id [ TypeParams ] "=" RefinedType .
Declaration = ValueDecl | FunctionDecl .
ValueDecl   = lower_id [ "!!" ] [ ":" RefinedType ] [ WithinClause ] "=" Expression .
FunctionDecl = lower_id [ TypeParams ] "(" [ FunctionParameterList ] ")" [ ":" RefinedType ]
               [ WithinClause ] "=" Expression .

ModuleWithin  = "within" AccessBound .
WithinClause  = "within" AccessBound .
AccessBound   = AccessTerm { "&" AccessTerm } .
AccessTerm    = AccessSpec | AccessName .
AccessName    = [ lower_id "." ] upper_id .
AccessDecl    = "access" upper_id "=" AccessBound .
AccessSpec    = "{" [ AccessField { "," AccessField } ] "}" .
AccessField   = lower_id ":" Expression .

CommandDecl   = "command" CommandWords "on" Expression [ "schema" Expression ] .
CommandWords  = "{" string_lit { "," string_lit } "}" .

ImportDecl      = "import" ( NamedImports | NamespaceImport | CommandImports ) "from" ImportPath .
ExportDecl      = "export" ( NamedImports | NamespaceImport | CommandImports ) "from" ImportPath .
CommandImports  = "command" CommandWords .
NamedImports    = "{" ImportSpecifier { "," ImportSpecifier } "}" .
ImportSpecifier = ( lower_id | upper_id ) [ "as" ( lower_id | upper_id ) ] .
NamespaceImport = "*" "as" lower_id .
ImportPath      = string_lit .
```

Declaration termination rules:

- A top-level declaration terminates at a newline, `;`, or end of file. Immediately before the end of file, `decl_end` may be omitted.
- Termination and continuation are determined identically to the statement termination rules of 6.5 (continuation tokens, continuation by line-leading tokens, and the handling of line-leading `(` and `[`). By the continuation rules, the right-hand side of a declaration can span multiple lines.
- `;` is an optional separator for writing multiple declarations on one line, and is not required at the end of a line.
- `as` and `from` are not continuation tokens (6.5). An `import` declaration must be written on one line, except inside the braces of `NamedImports` (which may span multiple lines by the open-bracket continuation rule). The closing `}` and the `from` clause must be placed on the same line.
- A line-leading `(` or `[` does not continue the preceding declaration and is interpreted as the start of a new declaration. Since a top-level declaration begins with `import`, `type`, or an identifier, this case results in a syntax error.
- The optional `!!` marker on a `ValueDecl` name declares a secret binding (6.10); it does not affect parsing of the rest of the declaration.
- A `<` following the name of a `FunctionDecl` or a `TypeAliasDecl` begins its type parameters (4.2), and needs no lookahead to recognize: the name of a declaration is otherwise followed by `(`, `!!`, `:` or `=`, and a declaration never begins with an expression, so `<` can be nothing else there. A `ValueDecl` takes no type parameters after its name, having no place to instantiate them; a lambda it binds may declare its own (6.1).
- Type parameters are not part of a declaration's name. `first<T>` declares the symbol `first`, which is what an import, an export and a duplicate-definition check see.
- `export` and `internal` are reserved words (3.3), so a leading marker is unambiguous and needs no lookahead: `Visibility` appears only at the start of a top-level declaration, and for `export` a following `{` begins an `ExportDecl` instead. Neither word can be a declaration name, and like every reserved word neither is a `lower_id` in any other position (4.2 covers what this means for field names).
- `export` is not a continuation token. An `ExportDecl` must be written on one line, except inside the braces of `NamedImports`; the closing `}` and the `from` clause must be placed on the same line.
- `schema` is a contextual keyword, like `on`: it is a keyword only after the environment of a command declaration, and remains usable as an identifier everywhere else. The environment expression ends before it, and it must be placed on the same line as the end of that expression; the schema expression may span lines by the open-bracket continuation rule.
- `within` is a contextual keyword (3.3). In a `FunctionDecl` it is placed on the same line as the end of the return type, or of the parameter list when there is none, and in a `ValueDecl` on the same line as the end of its type, or of its name when it has none, or it begins the next line (Signature lines, below); the `AccessSpec` may span lines by the open-bracket continuation rule, a line-final `&` continues the `AccessBound` (6.5), and the `=` follows the closing `}`, or the `AccessName`, of its last `AccessTerm`. Like the braces of `RunOptions` (6.7), an `AccessSpec` is not an object literal and builds no value.
- Signature lines: in a top-level `FunctionDecl` or `ValueDecl`, a line that begins with `within` or with the `=` of the declaration continues it while that `=` has not been reached outside brackets (6.5). The header can then put its parts on lines of their own, the `=` and the body last:

  ```lask
  type Version = Record<major: Number, minor: Number, patch: Number>

  bump_patch(v: Version): Version
    where it.major > v.major || (it.major == v.major && (it.minor > v.minor || (it.minor == v.minor && it.patch > v.patch)))
    = { major: v.major, minor: v.minor, patch: v.patch + 1 }

  test(): String
    within { outbound: false } =
    "offline"
  ```

  Such a line could begin nothing else there: a top-level declaration does not begin with `=`, and a `within` that begins a module constraint follows a declaration that is complete. A declaration that has no `=` of its own, such as a `ClassDecl`, is not continued. The rule is for top-level declarations only; a `FunctionStmt` takes no access constraint (6.5), and a line of a block that begins with `within` may be a call of a function of that name.
- `access` is a contextual keyword (3.3). An `AccessDecl` is written on one line up to its first `AccessTerm`; an `AccessSpec` may span lines by the open-bracket continuation rule, and a line-final `&` continues the `AccessBound` (6.5).
- `class` and `instance` are contextual keywords (3.3). A `ClassDecl` or an `InstanceDecl` is written on one line up to its `{`. The braces enclose a block, as those of `do` do (6.5), not an object literal: each method in them is ended by a newline or `;`, and an expression in a method spans lines by the continuation rules of 6.5. `ClassDecl` and `InstanceDecl` are defined in 4.6.

Access constraints:

- A `ModuleWithin` declares the **module constraint**, and a `WithinClause` the constraint of its declaration, a function or a value. Both bound the files and the network that what they cover may reach in the environments its commands run in, and the secrets those environments are given; their fields and their meaning are those of 10.11, which also defines how they are checked. They are checked statically, and nothing about them is evaluated.
- A module has at most one `ModuleWithin`. A second is a static error (`E-TYPE-WITHIN-SPEC`). It may be written anywhere among the module's top-level declarations, and covers all of them regardless of position: every declaration of the module, and every expression evaluated in the module's scope, including those typed into `repl` (11.9) and the commands `cmd` runs from the module's command declarations (11.8).
- A module constraint is a ceiling. A declaration's own constraint narrows it and cannot widen it: the constraint a declaration is checked against is the intersection of the two (10.11).
- A module constraint belongs to the module it is written in. It does not cover a module that imports it, nor one it imports; the declarations of a module it imports are still checked as part of whatever in it calls them (10.11).
- A `ValueDecl` takes a `WithinClause` as a `FunctionDecl` does, and it covers what its right-hand side reaches: for a lambda, what a call of it does, as for the function declaration that binds the same function (6.1); for any other value, what its evaluation does. `status: String within { outbound: false } = $[open] curl ...` is checked as a function with that constraint would be.

Access declarations:

- An `AccessDecl` names an access constraint: `access Offline = { outbound: false, inbound: false }` declares `Offline`, and `within Offline`, as a `ModuleWithin` or a `WithinClause`, is the constraint its `AccessBound` gives, as if it were written there. Nothing is evaluated: the name is replaced by what it names, and its fields are read and checked as 10.11 reads and checks those written in place.
- The name of an access declaration is in the namespace of type aliases (4.2). It is a public symbol unless it is marked `internal`, is imported, renamed and re-exported as a type alias is, and is written qualified, `m.Offline`, through a namespace import, in an `AccessName` only. A type alias and an access declaration of one name in one module are a duplicate definition (`E-NAME-DUPLICATE`).
- An `AccessName` names an access declaration visible in the module, by its bare name or qualified; anything else is a static error. A name that is neither an access declaration nor a type alias visible in the module, or a namespace with no such public symbol, is `E-NAME-UNDEFINED`; the name of a type alias, a built-in one included, is `E-TYPE-WITHIN-SPEC`. The name of an access declaration written where a type is is `E-NAME-UNDEFINED`, as an undefined type is (4.4): it is no type.
- An `AccessDecl` may name other access declarations in its `AccessBound`, but none that leads back to it: a declaration that names itself, directly or through the declarations it names, is `E-TYPE-WITHIN-SPEC`, reported at each name of the cycle. A name of it is then checked as if it were not written.

Conjunctions:

- An `AccessBound` of several `AccessTerm`s joined by `&` is their **conjunction**: an access set is within `A & B` when it is within `A` and within `B`. `access Sealed = Offline & Contained` names the conjunction, and `within Offline & { files: { ".": "ro", "dist": "rw" } }` refines a named constraint for one function without copying its fields.
- Each `AccessTerm` is a constraint of its own, read and checked as written (10.11): the terms are not merged into one `AccessSpec`, which they could not always be, since two `outbound` arrays such as `["*.github.com:443"]` and `["x.com:443"]` admit what no one array of egress entries does. A name stands for every term of the bound it names.
- `&` is commutative and idempotent, and `{}` is its identity, so a conjunction needs no parentheses, and none can be written.
- A field is given at most once in one `AccessSpec` (10.11); it may be given again in another term of the conjunction, whose bound then applies as well.
- A conjunction that admits nothing, such as `{ runs: ["local"] } & { files: "ro" }` (the access set of `#local` is within no constraint that gives `files`), is no error: each use it covers exceeds it, as it would exceed `runs: false`.
- Its `secrets`, when given, is `false`. The names an array gives are secret bindings of what the constraint covers (10.11), which a declaration written apart from it has none of; any other value is `E-TYPE-WITHIN-SPEC`.
- What is wrong with the fields of an access declaration is reported once, where it is declared, whether or not it is named. A constraint that names one is then checked as if it were not written.

- `CommandWords` is written in braces in every form — a declaration, an import and a re-export — so that the three read alike. The braces may span lines by the open-bracket continuation rule; the closing `}` and the `on` or `from` that follows it must be placed on the same line. After `export command`, the word after the closing brace decides the form: `on` begins a command declaration, `from` a re-export.

Command declarations:

- A command declaration registers each name as a **command word**: the name of a program that the given environment provides. It binds no value name. Command words are the sole means by which a command execution expression with no environment specification obtains an environment (6.6, 10.9); a module has the words it declares and those it imports (below).
- A name is a `string_lit` containing no interpolation. The set of command words a module has must be determinable without evaluating it, for the same reason 10.2 requires an image to be named by the head of an environment expression.
- A name is valid exactly when submitting it alone, as a whole command string, to the dispatch procedure of 10.9 yields exactly one candidate whose text is the name itself. Otherwise it is a static error (`E-TYPE-COMMAND-NAME`). The rule is stated against the procedure so that a name that could never be recognized in a command string is rejected where it is written; `docker-compose`, `7z` and `g++` are valid, while `my prog`, `a=b`, `/usr/bin/x` and `foo*` are not.
- The environment is any expression of type `Runnable` — an `Environment`, which conforms to it (4.4), or a runnable with its run options; any other type is a static error (`E-TYPE-COMMAND-ENV`). It is elaborated in the module that declares it, and evaluated when a command it selects runs, not when the module is loaded.
- The environment must not have an effect. It must not reach, directly or through the top-level declarations it references, command execution (15.5, and so no command execution expression), the filesystem (15.11), diagnostic output (15.12), nondeterministic generation (15.13), the functions that wait (15.7), or the standard input (9.3). Reachability over-approximates as enumeration does (11.4): a reference counts whether or not it is ever called. A violation is a static error (`E-TYPE-COMMAND-EFFECT`). Reading the variables of the process (15.9) is permitted.
- The restriction is what an environment has to satisfy for everything that reads it without running a task. Every image a declaration can name stays enumerable (11.4), since enumeration walks its expression; `cmd` can evaluate the environment without running anything and without consuming the standard input, which belongs to the program (11.8); and the environment means the same wherever the word is used, including in a module that imports it.
- `#local` is permitted, and is how a module states which programs it runs on the host.
- A declaration's words are **probed** when its environment, evaluated as `lask cmd` evaluates it (11.8), is a container environment that names no `platform`. The evaluation runs nothing and reaches no file, since the environment must have no effect (above), and a secret reference in it is left unresolved. Such a word is probed by `lask sync` (11.7), which records in the lock whether the image provides a program of that name (Lock file, below). A word whose environment is `#local` is not probed: the host's programs may be installed by the very tasks that run them.
- Before `run` or `eval` evaluates anything, and before `cmd` runs its command, a probed word recorded as missing from its image is an external I/O error (`E-IO-COMMAND-MISSING`, exit code `3`) when the invocation can reach a command execution expression whose environment dispatch selected through that word (10.9); for `run` and `eval`, reachability over-approximates as enumeration does (11.4). The image is found by evaluating the word's environment again, as the probe did. The word was declared as the name of a program the environment provides, and a command naming it would fail however it is written. The diagnostic names the word and its image. A word whose image the lock records nothing for is not checked.
- A command declaration takes a visibility marker like any other declaration. Omitting it is equivalent to `export`, and makes the words **exported command words** of the module; `internal` keeps them to it. Exporting a word changes nothing in another module until that module imports the word by name.
- The same word declared twice within one module, or both declared and imported, is a static error (`E-TYPE-COMMAND-DUPLICATE`). The names occupy no namespace shared with values or types, so they cannot collide with a declaration, a value import, or a type alias.

```lask
node = #node:20.20.2-alpine3.23
go(--proxy: String = ""): Runnable = #golang:1.25{ env: { "GOPROXY": proxy } }

command { "go", "gofmt" } on go(proxy = "direct")
command { "node", "npm", "npx" } on node
command { "docker-compose" } on #docker/compose:2.29.7
internal command { "mv", "rm", "ls" } on #local
```

Command schemas:

- A command declaration may give its words **command schemas** after `schema`: what options and subcommands each program takes, against which the command strings that run it are checked before execution. The expression has the expected type `Map<String, CommandSchema>`, keyed by words of the declaration, and must be a static value, known without evaluation as the command words are. `CommandSchema` and the types it is made of are built-in type aliases.
- The check applies to a command execution expression whose environment is selected by dispatch (10.9), to each simple command whose command word is plainly written and has a schema. It changes nothing about what runs: a finding is a static error (`E-TYPE-COMMAND-OPTION`) or an advisory (`W-COMMAND-OPTION`, 14.2), and an invalid schema is `E-TYPE-COMMAND-SCHEMA`.
- The types of a schema, what makes one valid, and how a command string is read against one are defined in Appendix A.

Command imports and exports:

- `import command { "node", "python" } from "path"` makes the named words, which must be exported command words of the target module, command words of the current module, with the environment the target declared for them. A word the target does not export is an error before type checking (`E-NAME-UNDEFINED`).
- The words are named, and no other form brings a command word in. A named import or a namespace import brings in none, and no wildcard form is provided. An import therefore changes the meaning of a command execution expression only by naming the command word, in the import itself.
- A command word is imported under its own text; there is no renaming. The word is the name of the program the environment runs, and importing it under another name would change what runs rather than what it is called.
- An imported word is not exported. `export command { "go" } from "path"` imports the words and exports them as well, as `ExportDecl` does for symbols.
- One declaration reached along two import paths — directly, and through a module that re-exports it — gives one command word, not two. A word imported from two different declarations is `E-TYPE-COMMAND-DUPLICATE`.
- `ImportPath` follows the resolution rules below, including the restriction of an external import to the entry module of a dependency. A dependency that publishes command words from several files re-exports them from its entry module.

```lask fragment
// tools/main.lask
go(--proxy: String = ""): Runnable = #golang:1.25{ env: { "GOPROXY": proxy } }
aws(--profile: String = ""): Runnable = #amazon/aws-cli:2.36.41{ env: { "AWS_PROFILE": profile } }
command { "go", "gofmt" } on go()
export command { "node", "npm" } on #node:20.20.2-alpine3.23
internal command { "helper" } on #local

// main.lask
import command { "go", "gofmt", "npm" } from "tools"
import * as tools from "tools"
command { "aws" } on tools.aws(profile = "dev")
```

Module loading unit:

- One source file is regarded as one module.
- A module can depend on other modules via `import` declarations.

Import path resolution:

- A module is at most 16,777,216 characters long. Reading stops there, so that a file with no end (`/dev/zero`) is an error rather than a check that does not finish.
- An `ImportPath` starting with `./` or `../` is a local import. It is resolved relative to the directory of the importing module.
- Any other `ImportPath` (a bare path) is an external import. It must consist of exactly one path segment, which must be a dependency name declared in the project file (see "External dependencies" below); otherwise it is a static error (`E-MODULE-UNRESOLVED`).
- If the dependency is a single `.lask` file, the dependency name is the module path (e.g. `import { send } from "notify"`).
- For a dependency fetched as a source tree (`git`, or an archive `url`), the dependency name resolves to `main.lask` at the root of the fetched tree. This is the tree's **entry module**, and it is the only file of the tree that an external import may reach.
- A path with a remainder (e.g. `"deploy-kit/deploy.lask"`) is a static error (`E-MODULE-DEEP-IMPORT`), even when the named file exists in the fetched tree. A publisher whose public API spans several files re-exports it from the entry module (`ExportDecl`, below).
- If the tree has no `main.lask`, the import is a static error (`E-MODULE-UNRESOLVED`).

Public scope and visibility:

- A `Declaration`, `TypeAliasDecl` or `AccessDecl` declared at the top level is a public symbol of that module, unless it carries the `internal` marker.
- Omitting the visibility marker is equivalent to `export`. The explicit form changes nothing about the meaning of the declaration; it exists so that a module can state its public surface where the surface matters.
- A declaration marked `internal` is not a public symbol. It is therefore unreachable by external import, by local import from another file of the same tree, by `ExportDecl`, by CLI invocation (11.2), and from the function listing of help display (11.6). References from within the same module are unaffected.
- The advisory diagnostic `W-EXPORT-INCONSISTENT` (14.2) is reported when one file mixes explicit and omitted markers, because an omitted marker may then be misread as non-public. The meaning is unambiguous in either case, so this is never an error.
- Local bindings defined inside a module (function parameters, bindings inside `do`, etc.) are not public.
- The same top-level symbol name must not be declared more than once within the same module.

Import forms:

- A named import `import { a, b } from "path"` brings only the specified names, among the public symbols of the target module, into the name resolution scope of the current module. If a specified name does not exist among the public symbols, it is an error before type checking.
- `import { a as b } from "path"` brings in the public symbol `a` under the name `b` (renaming import). The identifiers before and after renaming must be of the same kind (`lower_id` with `lower_id`, `upper_id` with `upper_id`).
- A namespace import `import * as m from "path"` refers to the target module through the namespace `m`. Public symbols are not brought in implicitly and are referenced in the form `m.symbol`.
- Type aliases and access declarations (`upper_id`) can be brought in by named import, which binds the bare name directly.
- A namespace import also makes the target module's public type aliases available, in type-annotation position only, qualified as `m.TypeName` (`QualifiedNamedType`, 4.2). This is the one context where a namespace member is written into a grammar position other than an expression: elsewhere, a namespace import brings in no names of its own and is referenced only as `m.symbol` in expressions (above). Bringing a type in by named import and referencing it through its module's namespace both denote the same declaration; a module may use either form, or both, for the same type.
- A namespaced type reference resolves against the same public/internal boundary as any other namespace reference: `m.TypeName` is well-formed only when `TypeName` is a public type alias (not `internal`) of the module `m` refers to.
- No form is provided that unconditionally brings in all public symbols (the names to be brought in are made explicit in the declaration).

Re-export (`ExportDecl`):

- `export { a, b } from "path"` is a named import whose bound names are, in addition, public symbols of the current module. The `ImportSpecifier` rules, including `as` renaming, are those of a named import.
- Because the names are bound as declarations and not as values, a re-exported function retains its parameter list: keyword parameters, defaults, variadics, and arity are preserved, and calls through the re-exported name follow 7.5 exactly as calls through the original declaration do. (A value binding such as `f = m.f` produces a function value instead, and calls through function values cannot supply keyword arguments (6.1).)
- Type aliases and access declarations may be re-exported.
- A name that is not a public symbol of the target module is an error before type checking.
- `ImportPath` may be a local path or a dependency name. Re-exporting from a dependency republishes that dependency's symbols as part of the current module's public API.
- No wildcard form is provided: there is no `export * from`. The names to be published are made explicit in the declaration, for the same reason that no bulk import form is provided.

Namespace re-export:

- `export * as ns from "path"` is a namespace import whose namespace is, in addition, a public namespace of the current module. Within the module, `ns` is bound as the namespace import `import * as ns from "path"` binds it.
- A module that imports the current one reaches its public namespaces through it: with `import * as m from "path"`, `m.ns` names the namespace and `m.ns.symbol` a public symbol of the module `ns` refers to, and a call `m.ns.f(...)` keeps `f`'s parameter list as a call through `m.f` does. A named import `import { ns } from "path"` binds `ns` as a namespace of the importing module. The same holds through any number of namespaces.
- A namespace is not a value: `m.ns` written where a value is expected is an error before type checking (`E-NAME-UNDEFINED`), as is a member that is not a public symbol of the module the namespace refers to.
- It brings no name in: only `ns` is published, and what it holds is reached only qualified, so the rule above still holds. A type alias is referenced through one namespace only (`m.TypeName`, 4.2); a public type of a re-exported namespace is reached by importing that module, or by the alias's own re-export.
- The public functions and values of a namespace the entry module re-exports are invoked by the CLI through their function path, the namespaces and the name as words or joined by `.`, `lask eval python env --image ...` or `lask eval python.env --image ...`, and listed by it as words (11.2, 11.6), through any number of namespaces.
- Same-name collision rules are those of namespace imports: `ns` must not be the name of a top-level declaration, of a name brought in by a named import or re-export, or of another namespace.

Evaluation timing of top-level declarations:

- A function declaration defines a closure and evaluates nothing at load time.
- The right-hand side of a top-level value declaration is evaluated lazily: at most once, on first reference, and the result is cached thereafter. A failure during this evaluation propagates from the referencing site.
- Consequently, importing a module never executes commands or produces effects by itself. Evaluation occurs only when a function is invoked or a value is referenced.

Rules for same-name symbol collisions:

- If a top-level declaration of the current module and a symbol brought in by a named import (under its post-renaming name) have the same name, it is an error before type checking.
- If the post-import names of named imports collide with each other, it is an error before type checking.
- If a namespace name of a namespace import is duplicated, or has the same name as a top-level declaration or an already-imported symbol, it is an error before type checking.

Handling of circular imports:

- The module dependency graph must be a directed acyclic graph (DAG). This requirement extends across external dependencies.
- Every form that names a module is an edge of the graph: a named or namespace import, a command import (`import command { ... } from`), and every re-export (`export { ... } from`, `export * as ns from`, `export command { ... } from`). A cycle through any of them is `E-MODULE-CYCLE`.
- If a circular import is detected, it is a module resolution error before execution.

External dependencies:

External Lask source code fetched over the internet is declared in the project file and imported by name. Code contains only the dependency name (intent); the source location, version, and integrity information are bound outside the code.

Project file:

- The default file name is `lask.json`, loaded from the base directory for module resolution. No per-invocation override of this file is provided (dependencies must be identical for every invocation).
- Schema:

```json
{
  "dependencies": {
    "deploy-kit": {
      "git": "https://github.com/example/lask-deploy-kit",
      "rev": "v1.2.0"
    },
    "notify": {"url": "https://example.com/tasks/notify.lask"}
  },
  "confirm": {
    "deploy": {"when": {"env": ["prod", "production"]}},
    "destroy": {},
    "reset_db": {"phrase": "reset #{db}"}
  }
}
```

- The top level has two keys, both optional: `dependencies` and `confirm` (below). Any other key is an error, so that a misspelt key is never silently ignored.
- The top-level `dependencies` map associates a dependency name (a string conforming to `lower_id`; 3.2) with an entry.
- An entry has exactly one source: `git` (a repository URL; `rev` — a tag or a full commit SHA — is required) or `url` (an archive or a single `.lask` file). A branch must not be given as `rev`.
- `git`, `rev` and `url` must not start with `-` and must not contain whitespace or control characters, so that no value can be taken for an option of the tool that fetches it. A `url` must be an `https://`, `http://` or `file://` URL, and a redirect followed while fetching it must not move from `https` to `http`. A violation is a static error (`E-MODULE-UNRESOLVED`), in the project file and in `lask deps add` (11.5) alike.
- Secrets (credentials, tokens) must not be written in this file.
- Entries are typically recorded with `lask deps add` (11.5). Rewriting the file keeps its `confirm` map.

Confirmation:

A project states which of its functions ask for a typed confirmation before they run (11.2). This is a guard against operational mistakes, not a security boundary. What must not happen at all is for the target's own permissions to prevent. Confirmation is declared here rather than in code, as dependencies are: code states what a task does, and whether running it needs a deliberate act is a property of the project.

- `confirm` maps a function name to an entry. The name is a public symbol of the entry module (a re-exported function included), as the CLI names it (11.2). An entry belongs to the declaration the name resolves to.
- `when` (optional) maps a parameter name to a non-empty array of values. Confirmation is required when any one of the named parameters equals one of its values. Without `when`, confirmation is always required.
- `phrase` (optional) is what has to be typed. `#{name}` interpolates the value of the parameter `name`. By default it is the value of the first parameter that matched `when`, and the function's name when there is no `when`.
- An entry takes no other key. Only the root project's file is read. A dependency's own `confirm` does not apply to whoever imports it.
- `check`, `run`, `eval` and `envs` check every entry against the program, whether or not anything calls the function. The function must be a public function of the entry module, every parameter `when` names and every parameter `phrase` interpolates must be a parameter of it, and every value in `when` must conform to its parameter's type, as a CLI argument would (11.2). A violation is a static error (`E-MODULE-CONFIRM-TARGET`) located at the entry's key in `lask.json`. A protection that silently stopped applying would be worse than none.

Lock file:

- The default file name is `lask.lock.json`, in the same directory. It records the resolution of the whole dependency graph, including transitive dependencies, and is intended to be committed.
- Schema:

```json
{
  "lock_version": 1,
  "modules": {
    "deploy-kit": {
      "git": "https://github.com/example/lask-deploy-kit",
      "requested": "v1.2.0",
      "rev": "171d51a6d4d004ea5ae4de6034f0d3c659e44221",
      "hash": "sha256-..."
    },
    "deploy-kit>notify": {"url": "https://example.com/tasks/notify.lask", "hash": "sha256-..."}
  },
  "images": {
    "#infra/Dockerfile": {"kind": "recipe", "tag": "lask/71bc04d9e2aa..."},
    "#.lask/deps/sha256-0cad.../images/unix/Dockerfile": {"kind": "recipe", "tag": "lask/9e46282b8259..."},
    "#alpine:3.20": {"kind": "registry", "ref": "alpine:3.20", "digest": "sha256:..."},
    "#golang:1.25": {"kind": "registry", "ref": "golang:1.25", "digest": "sha256:...", "commands": {"go": "present", "gofmt": "present"}}
  }
}
```

- Keys of `modules` are dependency paths: a direct dependency is its name; a transitive dependency is `parent>child`. Duplicate fetches of the same content are permitted and each occurrence is recorded (no version unification is performed).
- `rev` in the lock must be a full 40-hexadecimal-digit commit SHA. `requested` preserves the reference that was resolved.
- `hash` (a content hash of the fetched source) is required for every entry, in the form `sha256-` followed by 64 lower-case hexadecimal digits. The same entry must always yield identical source code.
- A lock entry whose `hash` or `rev` is not of its form is a static error (`E-MODULE-LOCK-STALE`).
- `images` records the container images the resolved graph requires (10.3). A key is `#` followed by the image: a registry reference as written in its head (6.7) (`#alpine:3.20`), or the path of a recipe's Dockerfile relative to the base directory, written without a leading `./` (`#infra/Dockerfile` for the head `#./infra/Dockerfile`). A recipe written in a dependency is keyed by its path under `.lask/deps` (Fetching and verification, below), which holds the dependency's content hash, so the recipes of two dependencies never share a key unless they are the same content. A recipe built with no network is keyed with `(build_network = "none")` after its path (10.3).
- A registry reference is recorded once for the whole graph, whichever module writes it: one reference names one image wherever it appears, and resolving it when a command runs (10.4) needs nothing but the reference. Its entry holds the reference as written (`ref`) and the digest it is pinned to (`digest`).
- The egress proxy (10.12) is recorded as a registry reference written with its digest, when the program requires it.
- An entry that no image of the program references any more is dropped when the images of the whole program are next materialized.
- `commands` records, for each command word declared on the image that `sync` probes (11.7), whether the image provides it: `"present"` or `"missing"`. A word that was not probed has no key, and an entry with none has no `commands`. Any other value is a static error (`E-MODULE-LOCK-STALE`).

Consistency:

- `check`, `run`, `eval`, and `envs` require a lock file that covers every declared dependency and agrees with the project file. Otherwise it is a static error (`E-MODULE-LOCK-STALE`).
- These subcommands must not write the lock file and must not resolve a dependency the lock does not already pin.

Fetching and verification:

- Dependencies are fetched into a per-project, content-addressed cache and verified against `hash` by the CLI (`lask sync`; 11.7). A verification failure is `E-IO-MODULE-HASH-MISMATCH`.
- The cache is located at `.lask/deps` under the base directory for module resolution, unless `LASK_CACHE_DIR` names another directory. A project may therefore be copied, cache included, to a machine without network access.
- Where the cache is does not reach the lock file. A recipe written in a dependency is recorded, in its lock key and in the context path its hash covers (10.3), by its path under `.lask/deps`, as if the cache were in its default place, and read from wherever `LASK_CACHE_DIR` puts it. A lock written on one machine therefore holds on another whose cache is elsewhere.
- The presence of an entry is not taken as proof of its content: a cache may be shared between projects or written by something other than `sync`. Every subcommand that resolves a dependency verifies its entry against `hash` when it uses it, at most once per resolution. An entry that is itself a symbolic link does not verify. `sync` replaces an entry that does not verify with a fresh fetch.
- A dependency must not contain symbolic links: their content would depend on the machine that reads them, outside what `hash` covers. A source that contains one is refused when it is fetched. The content hash of a tree never follows a link; it covers the link's own path and target text.
- A local import (`./`, `../`) in a module of a dependency must resolve inside that dependency's tree; a single-file dependency has no local imports. Otherwise it is `E-MODULE-UNRESOLVED`. What a dependency loads is thereby what its `hash` covers.
- If a tag recorded as `requested` later resolves to a different commit, `sync` reports `E-IO-MODULE-REV-MOVED`. This is distinguished from `E-IO-MODULE-HASH-MISMATCH`, which denotes content differing from the pinned hash for an unchanged reference.
- `check`, `run`, `eval`, and `envs` must not access the network for module resolution. If a declared dependency is not present in the cache, or fails verification, it is a static error (`E-MODULE-UNRESOLVED`).
- An external module may itself have a `lask.json`. Transitive dependencies are resolved independently per dependency (no version unification is performed; duplication across the dependency graph is permitted) and are recorded in the root project's lock file, each under its dependency path (`parent>child`).
- A `lask.json` that a fetched dependency carries but that is not a valid project file is a failure of that dependency in `sync` and `deps add`, reported with the dependency it belongs to; its dependencies are not taken to be none.

Examples:

```lask
// module: lib/math.lask
add(x: Number, y: Number): Number = x + y
```

```lask
// module: lib/types.lask
type Strings = Array<String>
joinWithComma(xs: Strings): String = join(xs, ",")
```

```lask fragment
// module: app/main.lask
import { add } from "./lib/math.lask"
import * as types from "./lib/types.lask"
import { send } from "notify"

export sum2(a: Number, b: Number) = add(a, b)
labels = ["a", "b", "c"]
internal csv = types.joinWithComma(labels)
notify_all(): Void = for_each(labels, \(x) -> send(x))

// types.Strings is a qualified reference to lib/types.lask's type alias
// Strings, made available by the namespace import above; no named import
// of Strings is needed alongside it.
describe(xs: types.Strings): String = concat("labels: ", types.joinWithComma(xs))
```

Here `notify` is an external dependency declared in `lask.json` as a single-file source. `sum2`, `notify_all`, and `describe` are public symbols (the marker on `notify_all` and `describe` is omitted, which is equivalent to `export`); `csv` is not.

```lask
// module: lib/deploy.lask
export rollout(--target: String = "staging"): String = $[#alpine:3.20] echo "#{target}"
```

```lask fragment
// module: main.lask
export { rollout } from "./lib/deploy.lask"
```

`rollout` is a public symbol of `main.lask` with its parameter list intact, so a consumer may call `rollout(target = "prod")` through it.

## 6. Expressions

This chapter defines the expressions of Lask. Every unit of execution in Lask is expressed as an expression.

```ebnf
Expression   = BinaryExpr [ "?" Expression ":" Expression ] .
BinaryExpr   = UnaryExpr | BinaryExpr binary_op BinaryExpr .
UnaryExpr    = PrimaryExpr | unary_op UnaryExpr .
PrimaryExpr  = operand | AccessorExpr | CallExpr | DoExpr | IfExpr | CaseExpr | ForExpr | TryExpr | AsyncExpr | AwaitExpr .

operand      = literal | lower_id | array_lit | object_lit | "(" Expression ")" | LambdaExpr | CommandExpr | EnvExpr .
array_lit    = "[" [ Expression { "," Expression } ] "]" .
object_lit   = "{" [ KeyValuePair { "," KeyValuePair } ] "}" .
KeyValuePair = ( lower_id | string_lit ) ":" Expression .

AccessorExpr = PrimaryExpr "." lower_id | PrimaryExpr "[" Expression "]" .
CallExpr     = PrimaryExpr "(" [ Arguments ] ")" .
Arguments    = Argument { "," Argument } .
Argument     = [ lower_id "=" ] Expression .
```

### 6.1 Function Parameters, Lambda Expressions, and Higher-Order Functions

```ebnf
FunctionParameterList = PositionalParameters [ "," VariadicParameter ] [ "," KeywordParameters ]
                      | VariadicParameter [ "," KeywordParameters ]
                      | KeywordParameters .
PositionalParameters  = PositionalParameter { "," PositionalParameter } .
PositionalParameter   = lower_id [ "!!" ] [ ":" RefinedType ] .
VariadicParameter     = "..." lower_id [ ":" ArrayType ] .
KeywordParameters     = KeywordParameter { "," KeywordParameter } .
KeywordParameter      = "--" lower_id [ "!!" ] [ ":" RefinedType ] [ "=" Expression ] .
LambdaExpr            = "\\" [ TypeParams ] "(" [ FunctionParameterList ] ")" [ ":" Type ] "->" Expression .
```

Meaning of the parameter notation:

- At declaration time, each parameter is clearly distinguished as a positional parameter (`name`), a variadic parameter (`...name`), or a keyword parameter (`--name`). The declaration order is: the sequence of positional parameters, the variadic parameter (at most one), then the sequence of keyword parameters (enforced by the grammar).
- Positional parameters are bound only by positional arguments. All are required and cannot have default values.
- Keyword parameters are bound only by name (`name = expression` in in-language calls, `--name <value>` on the CLI; 11.2). A keyword parameter with a default value expression is optional: when unspecified, it is completed with the default value. One without a default value expression is **required**: every call must bind it, and a call that does not is a static error (`E-TYPE-KEYWORD`). Like a positional parameter, a required keyword parameter without a type annotation has the type its uses give it (4.3).
- Required and optional keyword parameters may be declared in any order among the keyword parameters. A default value expression may refer to a required keyword parameter declared before it (8.3): `deploy(--target: String, --url = "https://#{target}.example.com")`.
- A default value expression is checked once, at the declaration, against the declared type of its parameter. Where the declaration has type parameters (4.2) they are opaque during that check, as everywhere else in the declaration (4.4), so the default has to be one that holds for every instantiation. This admits `--y: T = x` where `x` is a preceding parameter of type `T` (the evaluation environment of a default includes the parameters bound before it, 8.3), `--xs: Array<T> = []`, `--m: Map<String, T> = {}`, `--y: T | Null = null` and an identity lambda, and rejects `--y: T = 1`, whose type would otherwise depend on the instantiation. No rule forbids a default on a parameter whose type mentions a type parameter; conformance decides it.
- Binding a positional parameter by name, and binding a keyword parameter by position, are not possible (`E-TYPE-KEYWORD`).
- `--` is a lexeme that appears only as the declaration marker of a keyword parameter, and is not interpreted as a sequence of the operator `-`.
- Parameter names are used for references within the function body and for the binding interface of keyword parameters (references within the body use `name` for every kind).
- A positional or keyword parameter name may be marked `!!` to declare it a secret binding (6.10). A variadic parameter cannot be marked `!!`.
- The type of a positional or keyword parameter may be refined (4.7). Its predicate may read the parameters declared before it, and is checked at each call once every parameter is bound (8.3).

Keyword arguments:

- A call argument can specify a keyword parameter in the form `name = expression` (`Argument = [ lower_id "=" ] Expression`; beginning of Chapter 6).
- Positional arguments must be placed before all keyword arguments.
- The name of a keyword argument must match a keyword parameter name of the callee (the declaration parameter information of 7.5). Unknown names, naming of positional or variadic parameters, and duplicate bindings to the same parameter are static errors (`E-TYPE-KEYWORD`).
- Keyword arguments can be used only when the callee resolves statically to a function declaration or a lambda expression. Calls that resolve only to a value of function type (7.5) cannot consult the declaration parameter information, so they accept only positional arguments, and all keyword parameters are completed with their default values.
- A function declaration or lambda expression with a required keyword parameter therefore cannot become a function value: a call through the value could not bind it. Referring to such a declaration other than as the callee of a call (`map(xs, f)`, `g = f`, `ns.f` as an argument), and writing such a lambda anywhere but as the callee of a call, is a static error (`E-TYPE-KEYWORD`). A pipe (`x |> f`) is a call that gives no keyword arguments, so piping into such a function is a static error as well.
- A recursive call binds its arguments like any other call of a declaration: keyword arguments, defaults and variadic collection included. Since the declaration is still being checked, the type of a keyword parameter is taken from its annotation. One with a default and no annotation takes the type of its default (4.3), which is not known yet: a recursive call that gives it is a static error (`E-TYPE-KEYWORD`), and one that leaves it to its default is not.

  ```lask
  count(n: Number, --found: Number = 0): Number = n == 0 ? found : count(n - 1, found = found + 1)
  total(...xs: Array<Number>, --acc: Number = 0): Number = is_empty(xs) ? acc : total(acc = acc + sum(xs))
  ```
- Keyword arguments may be written in any order (e.g. `f(1, c = 3, b = 2)`).

Variadic parameters:

- Immediately after the sequence of positional parameters, at most one variadic parameter `...name` may be declared (keyword parameters are placed after it).
- The type annotation of a variadic parameter must be of the form `Array<T>`. If there is no annotation, it is `Array<T>` with `T` inferred from the uses of its elements (4.3). Within the function body it is referenced as a value of type `Array<T>`.
- A variadic parameter cannot have a default value expression. If zero corresponding positional arguments are given, the empty array `[]` is bound.
- The positional arguments remaining after all positional parameters have been bound are collected in written order and bound as one array. Each argument must conform to the element type `T`.
- A variadic parameter cannot be bound by a keyword argument (`E-TYPE-KEYWORD`).
- In the function type, a variadic parameter appears as one parameter of the corresponding array type (e.g. `sum(...xs: Array<Number>): Number` is `Function<Array<Number>, Number>`). Variadicity is not part of the function type and is retained as declaration parameter information (7.5). Therefore, in application via a function value (7.5), an array is passed explicitly as one positional argument.

Examples:

```lask
sum(...xs: Array<Number>): Number =
  reduce(xs, 0, \(acc: Number, x: Number) -> acc + x)

s1 = sum()
s2 = sum(1, 2, 3)

f: Function<Array<Number>, Number> = sum
s3 = f([1, 2, 3])
```

Examples:

```lask
greet(name: String, --prefix: String = "hello"): String =
  concat(prefix, concat(", ", name))

g1 = greet("alice")
g2 = greet("alice", prefix = "hi")
```

Lambdas with type parameters:

- A lambda may declare type parameters, written `<T>` or `<A, B: orderable>` after the `\`, as a function declaration does (4.2): `\<T>(x: T): T -> x`. Within the lambda they are opaque, as in a declaration (4.4), and they add to the type parameters of the declaration the lambda is written in. A name that is already one of those is a duplicate definition error (`E-NAME-DUPLICATE`): a type name means one thing throughout a declaration.
- A function value has no type variables of its own (4.4), so a lambda with type parameters is generic only where it is bound to a name: by a top-level `ValueDecl`, or by a `BindStmt` of a block (6.5). The name is then generic, and each reference instantiates it as a reference to a generic declaration is instantiated (4.4): a call from its arguments and the expected type, and a reference as a value from the expected type alone.
  - A top-level binding is a generic declaration in every respect, keyword parameters, defaults and variadic collection included (7.5), and the command line calls it as one (11.2).
  - A binding of a block is a value, so a call of it takes positional arguments only (7.5). It is generic for the rest of the block.
- A lambda with type parameters written anywhere else (an argument, a return value, an element, a callee written in place) is a static error (`E-TYPE-ILLFORMED`): it would be instantiated where it stands, so its type parameters could stand for nothing. A binding of one takes no type annotation, since the lambda gives its types; one with an annotation is `E-TYPE-ILLFORMED`.

```lask
largest = \<T: orderable>(xs: Array<T>): T -> last(sort(xs))

labels(): String = do {
  both = \<T: comparable>(x: T, y: T): Bool -> x == y
  "#{both(1, 1)} #{both("a", "b")} #{largest(["b", "c", "a"])}"
}
```

Function declarations and lambdas:

- `name(p1, p2, ..., pn) = body` binds the same function as `name = \(p1, p2, ..., pn) -> body`, and a call of either is checked and evaluated alike: both keep their declaration parameter information (7.5), so keyword arguments, defaults and variadic collection work through either. The parameter specification of `FunctionDecl` follows the same rules as the `FunctionParameterList` of `LambdaExpr`, and both may declare type parameters (above).
- An access constraint (`within`, Chapter 5) is a property of the declaration, and either form carries it: `name(p1, ..., pn) within W = body` and `name within W = \(p1, ..., pn) -> body` are checked against the same constraint.
- A declaration that refers to itself is checked against the type its annotations give, since it is still being checked when the reference is reached: for a function declaration, its return type and the types of its positional parameters; for a binding, the type annotation of the binding, or, when the binding is a lambda with its return type written, that lambda's type. A recursive declaration that gives neither is a static error (`E-TYPE-MISMATCH`).

Equivalence example:

```lask fragment
f(x) = x + 1
g = \(x) -> x + 1
```

The `f` and `g` above declare essentially the same function.

### 6.2 Operators

```ebnf
unary_op  = "!" | "-" .
binary_op = "*" | "/" | "+" | "-" | "==" | "!=" | "<" | "<=" | ">" | ">="
          | "&&" | "||" | "|>" | "<|" | ">>" | "<<" .
```

Operators are syntactic sugar for writing function application readably. Operators themselves cannot be user-defined, and the evaluator gives them fixed meanings.

Operator precedence, from highest to lowest, is as follows.

1. Unary operators `!` `-`
2. Multiplicative operators `*` `/`
3. Additive operators `+` `-`
4. Comparison operators `==` `!=` `<` `<=` `>` `>=`
5. Logical AND `&&`
6. Logical OR `||`
7. Composition operators `>>` `<<`
8. Application operators `|>` `<|`
9. Conditional operator `? :`

Operators of the same precedence associate from left to right, with these exceptions:

- The backward operators `<|` and `<<` associate from right to left, so each of the four reads in the direction its arrow points: `x |> f |> g` is `(x |> f) |> g`, `f <| g <| x` is `f <| (g <| x)`, that is `f(g(x))`, and `f << g << h` is `f << (g << h)`. Composition is associative, so for `<<` this decides only the grouping, not the meaning.
- `|>` and `<|` cannot be mixed at one level without parentheses, and neither can `>>` and `<<`, since they associate in opposite directions: `x |> f <| y` is a syntax error, and is written `(x |> f) <| y` or `x |> (f <| y)`. A composition inside an application needs none, as composition binds more tightly: `xs |> f >> g` is `xs |> (f >> g)`.
- The conditional operator associates from right to left.

The conditional operator `c ? a : b`:

- `c ? a : b` is syntactic sugar for `if (c) { a } else { b }` (6.4). It is the form of `IfExpr` whose branches are single expressions, and it is typed and evaluated exactly as that `IfExpr` is: `c` must be `Bool`, the two branches must have the same type `T`, which is the type of the whole expression (with no expected type, they may instead differ only as the joins of 4.3 allow, whose result is then the type of the whole expression), an expected type is propagated into both branches unchanged (4.3), and only the selected branch is evaluated.
- It binds more loosely than every binary operator, so the condition is a whole `BinaryExpr`: `xs |> is_empty ? 0 : 1` tests `is_empty(xs)`. Each branch is a whole `Expression`, so `c ? a || b : xs |> f` needs no parentheses.
- It associates to the right: `a ? x : b ? y : z` is `a ? x : (b ? y : z)`, and a conditional may stand in the middle branch without parentheses, as in `a ? b ? x : y : z`. A multi-way choice with more than two conditions is usually clearer as the condition form of `case` (6.4).
- A newline before a line-leading `?` or `:`, and after a line-final `?` or `:`, continues the expression (6.5), so a long conditional may put each branch on its own line. This is one way a branch can be a command execution expression other than the last one: a command string runs to the end of its line (6.6), so in `c ? $ echo a : $ echo b` the then branch swallows `: $ echo b`, while the three-line form below does not. The other is the braced form, which ends at its closing brace: `c ? ${echo a} : ${echo b}`.

```lask
greet(--loud = false, --name = "Lask"): String = do {
  word = loud ? "HELLO" : "hello"
  loud
    ? $[#local] echo "#{word}, #{name}!"
    : $[#local] echo "#{word}, #{name}."
}
```

The meaning of each operator is as follows.

- `!e` denotes Boolean negation.
- `e1 * e2`, `e1 / e2`, `e1 + e2`, `e1 - e2` denote arithmetic operations.
- `e1 == e2`, `e1 != e2` denote value comparison.
- `e1 < e2`, `e1 <= e2`, `e1 > e2`, `e1 >= e2` denote ordering comparison.
- `e1 && e2` does not evaluate the right-hand side when the left-hand side is false, and evaluates the right-hand side only when the left-hand side is true.
- `e1 || e2` does not evaluate the right-hand side when the left-hand side is true, and evaluates the right-hand side only when the left-hand side is false.
- `e1 |> f` is syntactic sugar for `f(e1)`.
- `f <| e1` is syntactic sugar for `f(e1)`.
- `f >> g` denotes function composition equivalent to `\(x) -> g(f(x))`.
- `f << g` denotes function composition equivalent to `\(x) -> f(g(x))`.
- A composition applied to one argument, `(f >> g)(x)`, is checked as `g(f(x))`, and `(f << g)(x)` as `f(g(x))`: each function is called with its argument, so a generic one, a method of a class among them (4.6), is instantiated by it, where referenced as a value with no type expected of it, it could not be (4.4).

The types of the operators are as follows.

- `!` is typed as `Function<Bool, Bool>`, and unary `-` as `Function<Number, Number>`: `-e` is `0 - e`.
- `*`, `/`, `+`, `-` are typed as `Function<Number, Number, Number>`.
- `<`, `<=`, `>`, `>=` are `<T: orderable> Function<T, T, Bool>` (4.4), and their operands are typed as the arguments of a call of it are: both have one orderable type, the wider of the two when one conforms to the other, as for `==`, and an empty literal takes the type of the other operand, on either side, as with `[] < xs` and `xs > []`. That type is orderable -- `Number`, `String`, a type with an instance of `orderable` (4.6), or a type parameter whose bound entails `orderable` -- and a type that is not orderable is `E-TYPE-BOUND`. Numbers are ordered by value, and strings by Unicode code point, as `sort` orders them (15.4); a value of another type by the `compare` of its instance, `a < b` being `compare(a, b) < 0`.
- `&&`, `||` are typed as `Function<Bool, Bool, Bool>`.
- `==`, `!=` are well-typed only when the type of one side conforms to the type of the other (4.4) and the wider of the two — the one conformed to — is a comparable type; the result type is `Bool`. In the terms of 4.4 they are `<T: comparable> Function<T, T, Bool>`, instantiated at the wider type, and a type that is not comparable is `E-TYPE-BOUND`. So `xs == ys` with `xs: Array<String>` and `ys: Array<String | Null>` compares at `Array<String | Null>`. An empty literal, `[]` or `{}`, is checked against the type of the other side, on either side, so `xs == []` and `[] == xs` compare two lists of the elements of `xs`; `[] == []` has nothing to give it a type, and is a comparison at `Array<Any>`. A comparison with an `Any` side is never well-typed, since `Any` is not comparable.
- The comparable types are limited to `Number`, `String`, `Bool`, `Null`, `Environment`, `Runnable`, `Array<T>` / `Map<K, T>` / `Record<...>` whose element, value, and field types are all comparable types, a union all of whose members are comparable types, and a type parameter whose bound entails `comparable` (4.4). This is the named bound `comparable` (4.2).
- Therefore `x == null` is well-typed when `x: String | Null`, since `Null` conforms to `String | Null` and that union is comparable. It compares values and does not by itself narrow the type of `x`; narrowing is a property of `case` (6.4).
- Applying `==` / `!=` to types containing `Function`, `AsyncHandle`, `Void`, or `Any` is a static error. To compare values of `Any`, first move to a concrete type with `cast` (15.8), or narrow with `case` (6.4), and then compare.
- Equality of structured values (`Array` / `Map` / `Record`) is determined by recursive structural comparison of elements, keys, and fields. Equality of `Environment` and `Runnable` follows 8.8.
- `e1 |> f` is well-typed when `e1: T` and `f: Function<T, R>` hold, and the type of the whole expression is `R`.
- `f <| e1` is well-typed when `e1: T` and `f: Function<T, R>` hold, and the type of the whole expression is `R`.
- `f >> g` is well-typed when `f: Function<T, U>` and `g: Function<V, R>` hold and `U` conforms to `V` (4.4), and the type of the whole expression is `Function<T, R>`.
- `f << g` is well-typed when `g: Function<T, U>` and `f: Function<V, R>` hold and `U` conforms to `V` (4.4), and the type of the whole expression is `Function<T, R>`.

The pipe and composition operators are syntactic sugar for making the passing of functions readable from left to right, and parentheses can be used to make the association order explicit.

The result of comparison operators and logical operators is `Bool`. The result of arithmetic operators is `Number`, and they must be evaluable as numeric operations. `+`, `-` and `*` are exact; `/` is exact when the quotient's decimal ends, as it does of any divisor whose digits are a product of twos and fives (`10 / 4` is `2.5`, `x / 1` is `x`), and otherwise is the quotient rounded to 34 significant digits, half to even, as an IEEE 754 decimal128 holds it (`10 / 3` is `3.333333333333333333333333333333333`, and `2 / 3` is `0.6666666666666666666666666666666667`). A divisor of `0` is `E-RUNTIME-DIV-BY-ZERO`, and a result beyond the range of `Number` (4.1) is `E-RUNTIME-VALUE`. The arithmetic operators, including `+`, are exclusively for `Number`; applying them to `String` is a type error. String concatenation is not done with an operator; use the built-in library function `concat` (15.3).

### 6.3 Asynchronous Invocation and Awaiting

```ebnf
AsyncExpr = "async" UnaryExpr .
AwaitExpr = "await" UnaryExpr .
```

This section defines the syntactic sugar `async` for asynchronous launching, and the built-in core function `await` representing waiting.

Definitions as functions:

- `spawn` is a core function that asynchronously launches the zero-argument function received as its argument and returns a result handle.
- `await` is a core function that receives a result handle and joins to the completion value.

Syntax rules:

- `async e` is syntactic sugar for `spawn(\() -> e)`. Because `async` needs to delay the evaluation of its operand `e`, it is provided as syntactic sugar rather than as a function.
- `await e` is a parenthesis-omitting form applying the core function `await` to the operand `e`. Writing `await (e)` is also parsed by the same rule as an `AwaitExpr` with a parenthesized operand, and the meaning is the same.
- The operand of `AsyncExpr` / `AwaitExpr` is a `UnaryExpr`. Therefore `await h |> f` is interpreted as `(await h) |> f`. To mean `await (h |> f)`, make it explicit with parentheses.
- `await` is a reserved word and can appear only in the form of an `AwaitExpr`. To pass it around as a function value, write `\(h) -> await h`.

Here `spawn` is the core function `async` expands to, and `async` refers to the built-in `spawn` whatever that name is bound to in scope (7.6). `await` is a reserved word, not a name.

Typing rules:

- When `e: T`, the type of `async e` is `AsyncHandle<T>`.
- When `f: Function<T>`, the type of `spawn(f)` is `AsyncHandle<T>`.
- When `h: AsyncHandle<T>`, the type of `await h` is `T`.
- Passing anything other than `AsyncHandle<...>` to `await` is a type error.

Evaluation rules:

- `async e` starts evaluation at the point of the call and immediately returns a handle value `AsyncHandle<T>` to the caller.
- `await h` suspends the current evaluation until `h` completes, and returns the result value after completion.
- Applying `await h` multiple times to the same handle returns the same completion result.
- If a failure occurs inside `async e`, that failure is re-raised at the time of `await h`.
- A handle is **consumed** when it is passed to `await`, `all`, or `race`, or when its computation is cancelled because a `timeout` body that started it was abandoned (15.7). A computation whose handle is never consumed is not cut short by the end of the top-level execution (`run` / `eval`, Chapter 11): the execution waits for it, including any computation it starts in turn, and then reports it as the advisory `W-ASYNC-UNAWAITED` (14.2). The report names where it was started and, if it failed, its failure. One that completed changes nothing else. One that failed fails the execution, as if its failure had been raised at the end of it: a failure nobody awaited is never lost, and a CI job that runs it does not pass. A computation whose failure is to be ignored says so, by catching it where it starts (`async try { ... } catch (e) { null }`, 6.9).
- A handle that can be seen from the text alone never to be consumed is reported statically as the advisory `W-ASYNC-UNUSED` (14.2): an expression of type `AsyncHandle<T>` or `Array<AsyncHandle<T>>` that is a statement of a block other than its last, so that its value is discarded (6.5); or a binding in a block of either type whose name no later statement of the block refers to. A handle that is referred to — awaited, passed to a function, stored, returned — is not reported, whether or not it is eventually consumed; `W-ASYNC-UNAWAITED` covers those at run time.

The execution environment may choose the concurrency mechanism for `async` (threads, an event loop, a remote execution queue, etc.) as implementation-defined, but must satisfy the typing rules and evaluation rules above.

### 6.4 Control Structures

```ebnf
IfExpr       = "if" "(" Expression ")" Block [ "else" Block ] .
CaseExpr     = "case" [ "(" Expression ")" ] "{" { CaseArm arm_end } "}" .
CaseArm      = ( CaseHeads | TypeHeads | "else" ) "->" Expression .
CaseHeads    = Expression { "," Expression } .
TypeHeads    = SingleType { "," SingleType } .
ForExpr      = "for" "(" lower_id ":" Expression ")" Block .
Block        = "{" { DoStmt } "}" .
arm_end      = newline | ";" .
```

Control structures are provided as the block-form expressions `IfExpr` / `CaseExpr` / `ForExpr`, and semantically they are handled by normalization to the core function `choose` and the collection function `map`. `if` / `case` / `for` are reserved words and can appear only in the expression forms of this section (the function-call forms `if(c, t, f)` / `for(xs, body)` are not provided).

`IfExpr` / `CaseExpr` / `ForExpr` are `PrimaryExpr` (beginning of Chapter 6) and can appear in any position where an expression can be placed, such as the right-hand side of a binding, a function body, or an argument.

`CaseExpr` is the multi-way conditional. It has two forms:

- With a scrutinee, `case (e) { ... }`: each arm head is either a value, compared with the value of `e` by equality (`==`, 6.2), or a type, tested against the runtime type of `e` (type dispatch). The two kinds of head may be mixed in one `case`.
- Without a scrutinee, `case { ... }`: each arm head is a condition of type `Bool`, tested in order. This form takes the place of a chained `else if`, which the grammar does not provide, because the `else` of an `IfExpr` always takes a `Block`. This form has no type heads, because there is no scrutinee to dispatch on.

Arm rules:

- A value head is an ordinary expression, not a binding pattern. `case (x) { y -> ... }` compares `x` with the value of `y`; it never binds `y`. Lask has no data constructors, so there are no destructuring patterns, and this is true of type heads as well: a type head selects an arm and narrows the scrutinee (below), and binds no new name.
- A head that begins with an `upper_id` is a type head, and any other head is a value head. The two are told apart by the leading token alone, with no backtracking, because an `upper_id` can never begin an expression in this language: there are no data constructors, and a namespace is a `lower_id` (7.2). A type head is written as a type (4.2) and may not itself be a union — alternatives within one arm are written with `,`.
- `null` and `Null` are both legal heads of the same test: the value head `null` compares by equality, the type head `Null` dispatches on the type, and because `Null` has exactly one value the two select the same arm and narrow identically (below). Prefer `Null` when the other arms of the same `case` are type heads, and `null` otherwise.
- An arm may list several heads separated by `,` (`"bash", "zsh" -> ...`). The scrutinee form selects such an arm when any of its heads selects — equality for a value head, the type check for a type head — and the condition form when any of its heads is `true` (which `||` expresses just as well). One arm's heads are either all value heads or all type heads; the two kinds are mixed across arms of one `case`, never within one arm.
- The body of an arm is an `Expression`, not a `Block`, as in `LambdaExpr` (6.1) — which is what an arm becomes after normalization. A sequence of statements is written as an explicit `do { ... }` (6.5), and a `{` directly after `->` is an object literal.
- Exactly one `else` arm is required, and it must be the last arm. A `case` with no arms, with no `else` arm, with more than one, or with an `else` arm that is not last, is a syntax error (`E-SYNTAX-CASE-ELSE`). Exhaustiveness is never inferred from the type of the scrutinee.
- An arm terminates at a newline, `;`, or immediately before the block terminator `}`, by the termination rules of 6.5.
- A newline before a line-leading `else` is a continuation and not a terminator (6.5), so no arm terminator is required before the `else` arm. An `IfExpr` in an arm body may likewise place its `else` block on the following line: an `else` followed by a `Block` continues that `IfExpr`, and an `else` followed by `->` begins the `else` arm.

Definitions as functions:

- `choose` is a core function that receives a condition value and two branch functions and evaluates only one of them.
- Iteration over collections is expressed with the purpose-specific core functions `map` / `filter` / `reduce` / `for_each` (15.4).
  - `map` applies the body function to each element and returns the results as an array in the same order.
  - `filter` keeps, in the same order, only the elements for which the predicate returns true.
  - `reduce` aggregates a collection into a single value with an initial value and a folding function.
  - `for_each` applies the body function to each element, discards the results, and returns `Void` (iteration for side effects).

Desugaring rules:

- `if (c) { ... } else { ... }` is syntactic sugar for `choose(c, \() -> do { ... }, \() -> do { ... })`.
- `if (c) { ... }` without `else` is syntactic sugar for `if (c) { ... } else { null }`, except when the type of its block is `Void`, where it is `if (c) { ... } else {}`.
- `for (x: xs) { ... }` is syntactic sugar for `map(xs, \(x) -> do { ... })`. However, when the type of the body block is `Void` (including an empty block), it is syntactic sugar for `for_each(xs, \(x) -> do { ... })` (`Array<Void>` is not constructed; 4.4).
- For iteration for side effects where the result array is unnecessary, either make the body of type `Void` or use `for_each` directly.
- `case (e) { p -> b; R }` is syntactic sugar for `do { s = e; choose(s == p, \() -> b, \() -> C) }`, where `s` is a fresh name that no source program can write (it therefore captures nothing and shadows nothing) and `C` is the expansion of the remaining arms `R`. Because the scrutinee is bound once, it is evaluated exactly once however many arms are tested.
- A type head expands the same way, with the condition being the runtime type test of `s` against the head type rather than an equality: `case (e) { M -> b; R }` is `do { s = e; choose(<s is M>, \() -> b, \() -> C) }`. The test `<s is M>` is the runtime type check of `cast` at target `M` (15.8) used as a predicate, without its conversion and without its failure.
- When the scrutinee is a plain local name `x` and the arm narrows it, the arm body is expanded with the narrowing in place: the branch function is `\() -> do { x = <narrowed x>; b }`, where `<narrowed x>` is `cast(s)` at the narrowed type when narrowing leaves exactly one member, and `s` itself otherwise. Each type parameter (4.2) the narrowed type mentions is replaced by `Any` for this conversion, and a narrowed type that is a type parameter is `s` itself (below). The rebinding is inside the branch function, so it is confined to that arm.
- An arm with several heads tests their disjunction: `p1, p2 -> b` produces the condition `s == p1 || s == p2` in the scrutinee form, and `p1 || p2` in the condition form.
- `case { c -> b; R }` (the condition form) is syntactic sugar for `choose(c, \() -> b, \() -> C)`. It introduces no binding.
- The final arm `else -> bz` expands to `bz` itself, as the false branch of the innermost `choose`.
- `case` introduces no core function of its own, and no new evaluation rule: every form of it is a nested `choose`.

Here `choose` is a core function that exists only to serve as a normalization target, and is not exposed in the built-in library: no name refers to it. `map` / `for_each` are functions of the built-in library (15.4) and at the same time the normalization targets of `for`; `for` refers to the built-ins whatever those names are bound to in scope (7.6).

Typing rules:

- `choose` is typed as `Function<Bool, Function<T>, Function<T>, T>`.
- `map` is typed as `Function<Array<T>, Function<T, U>, Array<U>>`.
- `filter` is typed as `Function<Array<T>, Function<T, Bool>, Array<T>>`.
- `reduce` is typed as `Function<Array<T>, U, Function<U, T, U>, U>`.
- `for_each` is typed as `Function<Array<T>, Function<T, U>, Void>` (the return type `U` of the body is arbitrary and the result is discarded. The type variable `U` is used rather than `Any` because a body that returns `Void` does not conform to one that returns `Any`, and the result of a function argument determines its type variable (4.4); `U` accepts a body of any return type through instantiation).
- An `IfExpr` is well-typed only when the condition expression is `Bool` and the types of the two branch blocks are the same `T`, and the type of the whole expression is `T`; or, with no expected type, when they differ only as the joins of 4.3 allow, whose result is the type of the whole expression.
- An `if` without `else` is typed as the `if` with `else { null }` it is sugar for. With no expected type, its block of type `T` is joined with `Null` (4.3), so its type is `T | Null`, reduced to canonical form (4.2): when the condition is false its value is `null`. When `T` is `Void` — a block run for its effect — the sugar has an empty `else` instead, and the type is `Void`.
- With an expected type `E` (4.3), the block is checked against `E`, and `Null` must also conform to `E`, unless `E` is `Void`. So `f(c: Bool): String | Null = if (c) { "x" }` is well-typed and `f(c: Bool): String = if (c) { "x" }` is a type error (`E-TYPE-MISMATCH`), whose remedy is an `else`.
- Without an expected type, a block whose type is given only by its context, such as `fail(e)` (15.7), is checked as `Void`, the type an empty `else` would give it. `if (bad) { fail(e) }` therefore stands as a statement that stops the function when `bad` holds.
- `T | Null` must be a type, so `T` must be a data type (4.2) when the value is used, as for every join with `Null` (4.3); a block of a function type or of `AsyncHandle<T>` is `E-TYPE-ILLFORMED`, and wants an `else`. A statement that is not the last of its block discards its value (6.5), and there the block may have any type, as the branches of every join may (4.3).
- A `CaseExpr` with a scrutinee is well-typed only when every value head's type conforms (4.4) to the type `S` of the scrutinee, and, when the expression has at least one value head, `S` is a comparable type (6.2). These are exactly the rules of `==`, because the expansion of a value head is a chain of `==`. A scrutinee of type `Any` is therefore a type error in a `case` having any value head, because `Any` is not comparable: dispatch on its type with type heads (below), or move to a concrete type with `cast` (15.8) first.
- A type head is well-typed only when `S` is a union and the head is one of its members, or when `S` is `Any` and the head is a type `cast` may target (a data type; 4.2, 15.8). `E-TYPE-MISMATCH` for a head that is not a member of the union, and `E-TYPE-ILLFORMED` for a head that is not a data type. Dispatching on the type of a value of any other type decides nothing statically — the answer is already known — so it is rejected rather than being allowed as dead code.
- A type head may name a refined alias (4.7). It is the type it refines for the rules above, and matches a value of that type only when the value satisfies the contract: the arm with `Port` takes a number that is a port, and a later `Number` arm the other numbers. Since it matches only some of its type's values, a refined head subtracts nothing for the `else` arm, and is no duplicate of a head of the type it refines.
- The two admissible scrutinees are exactly the two types whose runtime kind is not settled statically. `Any` admits every data type as a head, because nothing is known about it; a union admits only its own members, because everything else is known not to occur.
- A `case` all of whose heads are type heads does not require `S` to be comparable, since it performs no equality test. This is what makes `case` usable on an `Any`: `Any` is not comparable (6.2), so a value head on an `Any` scrutinee stays a type error while a type head is well-typed.
- A `CaseExpr` without a scrutinee is well-typed only when every arm head has type `Bool`.
- A `CaseExpr` is well-typed only when the bodies of all arms, the `else` arm included, have the same type `T`, and the type of the whole expression is `T`; or, with no expected type, when they differ only as the joins of 4.3 allow, whose result is the type of the whole expression.
- Two heads of the same `CaseExpr` that are literals denoting the same value are a static error (`E-TYPE-CASE-DUPLICATE`): the later arm can never be selected. Heads that are not literals are not compared with one another. Two type heads of the same `CaseExpr` denoting the same type are a static error for the same reason; two type heads denoting different types are not compared, even when one can match values the other also matches (below).
- A `ForExpr`, when the target expression is `Array<T>` and the type of the body block is `R` (`R` other than `Void`), has the type `Array<R>` as the whole expression.
- When the type of the body block is `Void`, the `ForExpr` is normalized to `for_each` and the type of the whole expression is `Void`.

Narrowing of the scrutinee:

Within the body of an arm, the scrutinee is known to be narrower than its declared type. That knowledge is given to the program under the following rules, which apply only when **the scrutinee is written as a plain local name**. Any other scrutinee still dispatches; it simply has no name whose type could be narrowed, because the name the normalization binds is fresh and unwritable (7.3).

- In the body of an arm whose heads are the type heads `M1, ..., Mk`, the name has type `M1 | ... | Mk`, reduced to canonical form (4.2). With the usual single head `M`, that is `M`.
- In the body of an arm selected by a value head of type `H`, the name has type `H` when `H` is a member of the union, and its declared type otherwise. Equality with a value of type `H` can only succeed for a value of type `H`. With several value heads it is the union of their types, by the same rule.
- In the body of the `else` arm, the name has the declared union with every member matched by a preceding arm subtracted: a type head `M` subtracts `M`, and the value head `null` subtracts `Null`, because `Null` has exactly one value and matching it exhausts the member. Any other value head subtracts nothing — `"a"` does not exhaust `String`. Subtracting every member but one leaves that member, and subtracting nothing leaves the declared type. When the preceding arms subtract every member, the `else` arm is unreachable but still required and still type-checked, and the name keeps its declared type there: there is no empty type.
- When the scrutinee's declared type is `Any` rather than a union, the arm rules above apply unchanged — an arm with the type heads `M1, ..., Mk` narrows the name to `M1 | ... | Mk` — and the `else` arm leaves the name `Any`. A type cannot be subtracted from `Any`, since `Any` has no members to remove, and a failed test tells a program nothing about what the value is.
- Narrowing is a property of `case` alone. `if (x == null) { ... } else { ... }` does not narrow `x` in either block.

The narrowed name is a binding of the arm body, so it shadows the outer binding inside that body and is invisible outside it (7.3). Where the narrowed type is a single type other than the declared one, the narrowed name is bound to the result of the same check-and-convert that `cast` performs at that type (15.8), so that a record value narrowed to `Map<String, T>`, or the reverse, reaches the body in the representation its type promises. Where the narrowed type is a union of two or more members, or is the declared type unchanged, the value is passed to the body as it is.

A type parameter has no run-time check: it is not a type `cast` may target (4.4), and within the body it is opaque, so its values need no particular representation. The conversion therefore treats each position of the narrowed type that is a type parameter as `Any`, which passes without checking (15.8). `x: T | Null` narrowed to `T` is passed as it is, and `xs: Array<T> | Null` narrowed to `Array<T>` is checked to be an array and its elements passed as they are:

```lask
or_default<T>(x: T | Null, d: T): T = case (x) {
  Null -> d
  else -> x                // x: T here, the value as the caller gave it
}

s(): String = or_default(find_env("HOME"), "/")
```

```lask
// The scrutinee is a name, so the else arm knows it is a String.
port(): Number = do {
  p = find_env("PORT")     // p: String | Null
  case (p) {
    Null -> 8080
    else -> to_number(p)   // p: String here
  }
}
```

Evaluation rules:

- An `IfExpr` first evaluates only the condition expression, and evaluates only the then block if true, or only the else block if false (following `choose` of 8.5). Without an `else` block, a false condition gives `null`, or nothing when the block is `Void`.
- A `ForExpr` evaluates the target collection, then traverses the elements from left to right, applies the body block, and aggregates the results into an array in the same order (following `map` of 8.5).
- A `CaseExpr` with a scrutinee evaluates the scrutinee exactly once, before any arm head. It then tests the heads in order, top to bottom and left to right within an arm, and stops at the first head that selects: a value head selects when it is equal to the scrutinee, and a type head selects when the scrutinee passes the runtime type check for that type. The remaining heads are not evaluated or tested, and only the body of the selected arm is evaluated. When no head selects, the body of the `else` arm is evaluated.
- A type head is tested and never evaluated: it is a type, not an expression, so it can neither fail nor have an effect.
- Because 15.8 accepts a record value and a string-keyed map value for either of `Record<...>` and `Map<String, T>`, and a record whose field names are numbers' text for `Map<Number, T>` as well, two type heads of one `case` can both match the same runtime value. Order decides, as it does for value heads: the first arm that selects wins. The same holds of `Runnable` and `Environment`: an environment value passes the check for `Runnable`, which it conforms to (4.4), so an `Environment` arm placed after a `Runnable` arm is never selected.
- A `CaseExpr` without a scrutinee evaluates the conditions in order and stops at the first that is `true`, evaluating only that arm's body. When none is `true`, the body of the `else` arm is evaluated.
- If evaluation of the scrutinee or of an arm head fails, the whole expression fails at that point, and no further head or body is evaluated (8.10).
- The interior of a `Block` follows the same statement rules as a `do` block (6.5), and the value of the block is the value of its final statement. The value of an empty block with no statements is `Void` (6.5).

Examples:

```lask
// Dispatch on a value. The scrutinee is evaluated once.
completion_dir(shell: String): String = case (shell) {
  "bash" -> "$HOME/.bash_completion.d"
  "zsh"  -> "$HOME/.zsh/completions"
  "fish" -> "$HOME/.config/fish/completions"
  else   -> fail({ code: 4, message: "unknown shell: #{shell}" })
}

// Several heads in one arm, and a statement sequence as an arm body.
deploy(--target: String = "dev"): String = case (target) {
  "dev", "staging" -> $[#local] ./deploy.sh #{target}
  "prod" -> do {
    $[#local] ./check_approval.sh
    $[#local] ./deploy.sh prod
  }
  else -> fail({ code: 2, message: "unknown target: #{target}" })
}

// The condition form, in place of a chained else if.
level(n: Number): String = case {
  n >= 500 -> "error"
  n >= 400 -> "warn"
  else     -> "info"
}

// Type dispatch over a union, with the scrutinee narrowed in each arm.
render(v: Number | String | Null): String = case (v) {
  Null   -> "(none)"
  Number -> to_string(v)      // v: Number here
  else   -> v                 // v: String here, the only member left
}

// The common case: a lookup that may find nothing.
base_url(): String = do {
  u = find_env("BASE_URL")    // u: String | Null
  case (u) {
    Null -> "http://localhost:3000"
    else -> u                 // u: String here
  }
}

// Dispatch on the shape of decoded input. The scrutinee is Any, so any
// data type may be a head, and the else arm leaves it Any.
summarize(): String = do {
  v = from_json(stdin)                     // v: Any
  case (v) {
    String        -> v                     // v: String here
    Array<String> -> join(v, ", ")         // v: Array<String> here
    Null          -> "(empty)"
    else          -> to_json(v)            // v: Any still
  }
}
```

### 6.5 Procedural Notation

```ebnf
DoExpr     = "do" Block .
DoStmt     = ( BindStmt | FunctionStmt | ExprStmt ) stmt_end .
BindStmt   = lower_id [ "!!" ] [ ":" RefinedType ] "=" Expression .
FunctionStmt = lower_id [ TypeParams ] "(" [ FunctionParameterList ] ")" [ ":" RefinedType ] "=" Expression .
ExprStmt   = Expression .
stmt_end   = newline | ";" .
```

Here `Block` is the block defined in 6.4 (`"{" { DoStmt } "}"`), and `newline` is the newline token defined in 3.3. Immediately before the block terminator `}`, `stmt_end` may be omitted.

Binding annotations:

- A `BindStmt` takes an optional type annotation, in the same shape as a `ValueDecl` (5): the `!!` marker attaches to the name and the annotation follows it, as in `a!!: String = e`.
- The annotation is the expected type for the right-hand side and the declared type of the binding, by the rules of 4.3. The right-hand side must conform to it (4.4). Without an annotation the binding adopts the type of its right-hand side, as before.
- The annotation follows the type well-formedness rules of 4.2, and `Void` is not among the positions those rules allow: a binding cannot be annotated `Void` (`E-TYPE-ILLFORMED`), because a `Void` value must not be used as a value (4.4).
- When the annotated binding is the last statement of the block, its declared type is the type of the block, and so must conform to whatever the block's context requires.
- This is how an expression that needs an expected type gets one inside a block. `cast` (15.8) is the case that motivates it: `cfg: Record<name: String> = cast(from_json(stdin))` concretizes the target from the annotation, where an unannotated binding would have nowhere to state it.
Functions declared in a block:

- A `FunctionStmt` declares a function in a block as a `FunctionDecl` does at the top level (5), without an access constraint: `g(x: Number): Number = x + 1` binds what `g = \(x: Number): Number -> x + 1` binds, a generic one included (6.1), and is a binding of the block in every respect, positional calls only among them (7.5).
- No expression statement is followed by `=`, so a statement that begins as a call and reaches one after its parentheses and return type is a `FunctionStmt`: `g(x)` alone is a call, and `g(x) = e` a declaration.
- Like every binding of a block, it is in scope after its statement and not in its own right-hand side (7.3), so it does not call itself: a reference to its name there is `E-NAME-UNDEFINED`, and a function that calls itself is declared at the top level.

```lask
twice_plus_one(n: Number): Number = do {
  inc(x: Number): Number = x + 1
  twice<T>(f: Function<T, T>, x: T): T = f(f(x))
  twice(inc, n)
}
```

The block forms of `if` / `case` / `for` are expressions (the `IfExpr` / `CaseExpr` / `ForExpr` of 6.4), so no dedicated statement forms exist. They appear as an `ExprStmt` or as the right-hand side of a `BindStmt`.

Statement termination rules:

- A statement inside a `do` block terminates at a newline, `;`, or immediately before the block terminator `}`.
- `;` is an optional separator for writing multiple statements on one line, and is not required at the end of a line (writing it there is not an error).
- A newline that falls under any of the following is not regarded as statement termination and is treated as continuation of the statement.
  - A newline at a position where a bracket opened inside the statement (`(`, `[`, `{`) has not yet been closed
  - A newline at a position where the token at the end of the line is a continuation token. The continuation tokens are limited to the following: `=`, `,`, `:`, `?`, `->`, binary operators (`|>`, `+`, `==`, etc.; the `binary_op` of 6.2), `!`, and the `&` of an `AccessBound` (Chapter 5)
  - A newline where the leading token of the next line is a binary operator (`|>`, `+`, `==`, etc.), or the `?` or `:` of a conditional expression (6.2)
  - A newline where the leading token of the next line is `else` (continuation after the closing `}` of the then block of an `IfExpr`). Inside a `case` block the same rule is what lets an `else` arm begin a line (6.4)
  - A newline where the leading token of the next line is `catch` or `finally` (continuation after the closing `}` of a block of a `TryExpr`)
  - A newline before a line-leading `within`, or a line-leading `=`, while the header of a top-level function or value declaration is open: the declaration begins with its name and has not reached its `=` outside brackets (Signature lines, Chapter 5)
  - A newline before or after the `where` or `where!!` of a refinement (4.7): a `where` right after the end of a type — a type name or the `>` closing its type arguments — that leads the next line and is not followed by `=` or `:`, which would declare a value named `where`, or a `where` or `where!!` that ends the line
- `as` and `from` are neither continuation tokens nor leading tokens of continuation. A line-leading `as` or `from` does not continue the preceding statement or declaration (see the constraints on `import` declarations in Chapter 5).
- A list separated by `,` and closed by a bracket may end with a `,` after its last item: the parameters and arguments in `(...)`, the items of an array literal `[...]`, the entries of an object literal, of run options and of an `AccessSpec` in `{...}`, the names of an import, a re-export and a command declaration in `{...}`, and the type arguments, type parameters and record fields in `<...>`. It changes nothing: `[1, 2,]` is `[1, 2]`. A list with no items takes no `,`, and the heads of a `case` arm, which no bracket closes, take none after their last.

  ```lask
  envs: Map<String, Environment> = {
    "local": #local,
    "alpine": #alpine:3.22.2,
  }
  ```

- A line-leading `(` or `[` is interpreted as the start of a new statement. The call argument list or index access of the preceding statement must not begin with a line-leading `(` or `[`.
- Because numeric literals do not include a sign (3.3), a line-leading `-` or `+` is always uniquely interpreted as continuation of the preceding statement (a binary operator).
- In the rules and examples from this section onward, the statement separator `;` may be read as a newline. The two are synonymous as statement termination.
- These rules (determination of termination and continuation) also apply identically to the termination of top-level declarations (the declaration termination rules of Chapter 5).

Procedural notation is syntactic sugar to ease gradual migration to the expression-centered core language. `do` is syntactic sugar for sequential evaluation, and `if (...) { ... } else { ... }` / `case (...) { ... }` / `for (...) { ... }` are normalized by the rules of 6.4 into expressions that use `choose` / `map`.

Purpose and design policy:

- While allowing a procedural appearance, the semantics are unified into function application and expression evaluation.
- `do` gives only sequential evaluation order and introduces no execution model of its own.
- Control is always lowered to functions (`choose` and collection functions such as `map`), avoiding duplication of evaluation rules.

Desugaring rules:

- The desugaring rules for `if (...) { ... } else { ... }` / `case (...) { ... }` / `for (...) { ... }` follow 6.4.
- `do { e }` is equivalent to `e`.
- `do { v = e1; s2; ...; sn; }` is normalized to an expression that first evaluates `e1`, binds it to `v`, and then evaluates `s2 ... sn`.
- `do { e1; s2; ...; sn; }` is normalized to an expression that discards the value of `e1` and evaluates `s2 ... sn`.

Sequential execution sugar:

- `do { stmt1; stmt2; ...; expr; }` is syntactic sugar for sequential execution that evaluates each statement in order and returns the value of the final expression.
- Bindings inside `do` become visible in order and can be referenced by subsequent statements.

No early return:

- Lask has no `return` statement. The value of a function is the value of its body, and the value of a block is that of its last statement, so a function leaves only at its end. Writing `return` is a syntax error (`E-SYNTAX-UNEXPECTED-TOKEN`; 3.3).
- A choice between values is written as one: `if (c) { a } else { b }`, `c ? a : b` (6.2), or `case` (6.4), with the rest of the function in the branch that continues it.
- A condition under which a function must stop is a failure: `if (bad) { fail(e) }` (6.4, 15.7) stops it, and the statements after it run only when `bad` does not hold.

Typing rules:

- A `BindStmt` is well-typed if its right-hand `Expression` is well-typed.
- An `ExprStmt` is well-typed at any type `T`, but contextually its value is not passed to the next statement.
- The type of the whole `do` is the type of the last statement (the trailing `ExprStmt` or an expression equivalent to it). If it has no statements, it is `Void`.
- Empty blocks (`do {}`, and including empty `Block`s of the `IfExpr` / `ForExpr` of 6.4) are permitted. The type of an empty block is `Void`, and its evaluation result is `Void`.
- Even when the right-hand side of a `BindStmt` has type `Void`, the binding itself is possible, but the bound name cannot be referenced as a value (4.4).
- The typing rules for `IfExpr` / `CaseExpr` / `ForExpr` follow 6.4 (the same when they appear as the right-hand side of a `BindStmt` or as the final statement).

Evaluation rules:

- Statements inside `do` are always evaluated from top to bottom.
- If evaluation of the right-hand side of a `BindStmt` fails, the whole `do` fails at that point and subsequent statements are not evaluated.
- The evaluation rules for `IfExpr` / `CaseExpr` / `ForExpr` follow 6.4.

Scoping rules:

- An identifier introduced by a `BindStmt` inside a `do` block is in effect within the same block after that statement.
- Bindings inside a block of `if` / `for` and inside the body of a `case` arm (6.4) do not leak outside it. The name the normalization of a `case` scrutinee binds is fresh and cannot be referenced by any expression written in the source (6.4).
- The iteration variable `x` of `for (x: xs)` is in effect only inside the body block.

Examples:

```lask
build() = do {
  image = "app"
  tag = "latest"
  $[#local] docker build -t #{image}:#{tag} .
  "ok"
}

classify(n: Number) = do {
  if (n > 0) {
    "pos"
  } else {
    "non-pos"
  }
}

labels(xs: Array<String>) = do {
  for (x: xs) {
    concat("item:", x)
  }
}

publish(tag: String): String = do {
  if (tag == "") { fail(error(2, "no tag")) }
  r = $*[#local] ./release.sh #{tag}
  r.code != 0 ? r.stderr : "released"
}

notify(--verbose = false) = do {
  if (verbose) { log("notifying") }
  $[#local] ./notify.sh
}
```

### 6.6 Command Execution Expressions

```ebnf
CommandExpr   = "$" [ stream ] [ "[" Expression "]" ] ( "{" braced_string "}" | shell_string ) .
stream        = "1" | "2" | "*" .
shell_string  = { shell_char | interpolation | raw_hole } .
braced_string = { braced_char | "{" braced_string "}" | "\{" | "\}" | interpolation | raw_hole } .
raw_hole      = "#!{" Expression "}" .
shell_char    = unicode_char .
braced_char   = unicode_char | newline .
```

Here `shell_char` is `unicode_char` (the common lexical element of Chapter 3; excluding newlines), and `braced_char` is any character other than `{` and `}`, newlines included. A command string terminates at the end of the line, and a **braced** command string at its closing brace (details follow the lexical rules of this section).

A command execution expression is syntactic sugar for concisely writing shell command execution. Semantically it is handled by normalization to the built-in function `run`. The stream specifiers `1`, `2`, and `*` derive from file descriptor numbers and select which part of the command's result is received (`1` = standard output, `2` = standard error, `*` = the entire result).

Definition as a function:

- `run` is a core function that executes a command in the specified execution environment and returns the entire result (exit code, standard output, standard error).
- Its signature is `run(env: Runnable, cmd: String): CommandResult`; an `Environment` conforms to `Runnable` (4.4). The execution environment is a required positional parameter: there is no default execution environment (10.1).
- `run` succeeds regardless of the exit code as long as the command completes (8.7). Failures occur only for execution infrastructure faults (unresolvable environment, inability to connect, inability to launch the command, etc.).

The `CommandResult` type:

- `type CommandResult = Record<code: Number, stdout: String, stderr: String>` is defined as a built-in type alias. `CommandResult` must not be overridden by user-defined type aliases or value declarations.
- `code` is the exit code of the command, and `stdout` and `stderr` are the contents of the respective streams. The construction rules follow 8.7.

Desugaring rules:

- `$*[env] cmd` is syntactic sugar for `run(env, "cmd")`.
- `$[env] cmd` and `$1[env] cmd` are syntactic sugar for the following expression (`r` is a fresh identifier that does not collide with others).

  ```lask fragment
  do {
    r = run(env, "cmd")
    if (r.code == 0) { r.stdout } else { fail({code: r.code, message: r.stderr}) }
  }
  ```

- `$2[env] cmd` is syntactic sugar for the expression above with its success branch replaced by `r.stderr`.
- A form written without an environment specification (`$ cmd`, `$1 cmd`, `$2 cmd`, `$* cmd`) expands identically, with the environment supplied by dispatch (10.9) over the command string. When dispatch selects no environment the expression is a static error (`E-TYPE-COMMAND-NOENV`); there is no fallback.
- Only core functions (normalization to `run`, `fail`, and `choose`), a record literal and the internal escaping of the holes (Escaping, below) appear in the expanded forms, and they refer to the built-ins whatever those names are bound to in scope (7.6), so the behavior can never be changed by user definitions.
- `#{e}` and `#!{e}` inside a `shell_string` are evaluated first as string interpolation, and the post-interpolation string is passed as the command body. The value of each `#{e}` hole is escaped before it is substituted, and that of each `#!{e}` hole is not (Escaping, below).

Lexical rules:

- The command string extends from immediately after `$` (immediately after the stream specifier if present, or after the closing `]` if an environment specification is present) to the end of the line. The newline is the terminator of the command string and is treated as the newline token of 3.3. The stream specifier and environment specification must follow `$` without intervening whitespace.
- When nothing but spaces and tabs follows the head (`$`, its stream specifier and its environment specification) on its line, the command string is on the next line instead: it extends from the first character of that line other than spaces and tabs to the end of that line, and the newline that ends it is the terminator. That line must be indented deeper than the line of the head, counting the spaces and tabs that begin each line, a tab as one, and must not be blank. Line continuation with `\` applies to it as to any command string. The newline after the head is then no terminator: the next line belongs to the command, not to another statement or declaration.

  ```lask
  test_web() = $[#node:24.21.0-alpine3.24]
    cd web && npm ci --no-audit --no-fund && npm test
  ```

- A command string is never empty. A head followed on its line by nothing, and on the next by a line that is blank or not indented deeper, is a syntax error (`E-SYNTAX-UNEXPECTED-TOKEN`). The next-line form is unbraced: a `{` that begins the next line begins an unbraced command string, and a braced command opens its brace on the line of its head.
- When the first character there other than spaces and tabs is `{`, the command is **braced**: its command string is what lies between that `{` and the `}` that closes it, and what follows the `}` is not part of it, so the expression may go on on the same line. `${uname -s}`, `$ { uname -s }`, `$*{ls}` and `$[#alpine:3.22] {ls}` are braced commands. A shell brace group written as a whole command, `$ { a; b; }`, is therefore read as a braced command; since every command runs in a shell of its own (10.2), the group added nothing.
- Inside a braced command, braces are counted to find the closing one, whatever the shell quoting around them: every `{` opens and every `}` closes, so the braces of `'{"a": {"b": 1}}'`, `awk '{print $1}'`, `${HOME}` and `find . -exec rm {} \;` are inside the command. The braces of a hole are the hole's own. A brace written right after `\` is not counted, and the `\` is kept: `\{` and `\}` reach the shell as written, as `\{2\}` in a regular expression, or `echo \}`, needs. A brace the command must hold unpaired inside quotes, where the shell would keep a `\`, is written as a hole: `${sed 's/#{"}"}/x/' f}`.
- Leading and trailing whitespace of a braced command string, newlines included, is removed, except a space or tab written after an unescaped `\`, which the shell reads as part of a word: `${echo a\ }` is `echo a\ `. Inside it, a newline is part of the command string, read by the shell as the shell reads it; a line ending in `\` is joined to the next as in an unbraced command. A braced command with nothing between its braces, or whose closing brace never comes, is a syntax error.
- Leading and trailing whitespace of the command string is removed, except a space or tab written after an unescaped `\` (`$ echo a\ ` keeps its last space, and `$ echo a\\ ` does not), and internal whitespace is preserved as is.
- If the line ends with `\`, it is a continuation line; the `\` and the newline are removed and the next line is concatenated.
- Inside the command string, the shell's `;`, quotation marks, pipes, etc. can be used without escaping.
- `#{` starts an interpolation, and `#!{` a raw hole. To include a literal `#{` or `#!{`, write `\#{` or `\#!{`. A `#` followed by neither `{` nor `!{` is treated as an ordinary character, so `$ echo '#!/bin/sh'` needs no escape.
- A raw hole exists only in a command string. In an interpreted string (3.3), `#!{` is ordinary text: `"#!{x}"` is the five characters it shows.
- Inside `do`, the newline that terminates a command string simultaneously serves as statement termination (6.5).
- An unbraced command string always terminates at a newline, but the enclosing expression can be continued by a binary operator on the next line following the continuation rules of 6.5. For example, placing `|> trim` on the line after `$[#local] git --version` is interpreted as `run(#local, "git --version") |> trim`.
- All tokens on the same line after an unbraced command execution expression become part of the command string. Therefore, no subsequent tokens of the expression (closing brackets, etc.) can be placed on the same line. A command that has to be followed on its line — by `|> trim`, by the `)` of a call, by the `,` of a list — is written braced: `${git --version} |> trim`, `retry(delays, \() -> ${make test})`.

Here `run` is a core function (15.5), which the command sugar refers to whatever the name `run` is bound to in scope (7.6).

Escaping:

- A hole substitutes its value as text: the shell expands what is substituted to exactly the stringified value (6.2), and never parses it as shell source. Which escaping that takes depends on the shell quoting the hole is written in, read from the literal text of the command string with the POSIX rules, comments, here-documents, expansions and command substitutions included:
  - Outside quotes, the value is substituted as one shell word, as `shell_quote` writes it (15.5): `$ cp #{src} dist/` copies the file `src` names, whatever characters it holds.
  - Inside `"..."`, each `\`, `"`, `$` and `` ` `` of the value is preceded by `\`: `$ echo "hello, #{name}"` prints the name.
  - Inside `'...'`, each `'` of the value is written `'\''`: `$ grep -q '^#{name}:' /etc/passwd`.
  - Inside `"..."`, where the value would continue what is before it, a `$` or a variable's name (`"$HOME#{suffix}"`), and inside `"..."` in a command substitution, the quotes are closed for the value and reopened: `"$HOME"'<value>'""`.
- `$(...)` is read as a script of its own, so a hole in it is escaped for the quoting it has there, whatever quotes the substitution is in: in `"$(basename #{path})"` the hole is outside quotes. So is a substitution in backquotes, where each `\`, `$` and `` ` `` of the escaped value is preceded by a further `\`, which the shell removes.
- Where no escaping keeps a value from being read as something else, or the shells differ on where the construct before it ends, a hole is a static error (`E-TYPE-COMMAND-SYNTAX`) that says why. These are a hole:
  - in a comment, which a newline of the value would end;
  - in a here-document, which a line of the value could end;
  - in an arithmetic expression, `$((...))`, `((...))` or `$[...]`, which the shell evaluates;
  - in a parameter expansion `${...}`;
  - in `$'...'`, and after one that holds a backslash;
  - right after an unquoted `$`, or after a `\` that would escape the value's first character;
  - in backquotes inside backquotes;
  - in a command substitution, or after it, once it holds a comment, a here-document or a `case` before the hole; and after an arithmetic or parameter expansion, or a here-document, whose end cannot be told.

  A shell variable carries the value to most of them: `$ v=#{text}; cat <<EOF` with `$v` in the document.
- What a program does with an argument is not followed. One that parses its argument as a program of its own reads the value in it as such: in `$ sh -c 'echo #{x}'`, the inner shell runs what `x` holds. Give the value as an argument of its own, `$ sh -c 'echo "$1"' sh #{x}`, or in `env`.
- A raw hole `#!{e}` is substituted without escaping, so the shell parses the value: `$ go build #!{flags}` passes each flag in `flags` as a word of its own. It is written with its own delimiter, not with a function, so that what the shell parses is visible where the hole is written: no expression inside an ordinary hole, whatever function it calls, is substituted unescaped. Because the shell parses the value, a value from outside the program (an argument, a file, a command's output) must not reach a raw hole: it would run what it contains.
- The escaping is POSIX shell escaping, which the shell of every environment reads (10.2).
- Only holes of a command execution expression are escaped. A string passed to `run` (15.5) is a command line as it is, so a value interpolated into it is quoted with `shell_quote` where it needs to be.
- The escaping is part of the desugaring: it is written with internal builtins that no program can name, so user definitions cannot change it.

Shell syntax:

- A command string must be well formed as POSIX shell syntax, as far as it can be read from the text alone. A violation is a static error (`E-TYPE-COMMAND-SYNTAX`), reported whether the environment is specified or selected by dispatch (10.9), and before dispatch is attempted. The check exists so that a command that every POSIX shell would reject is rejected where it is written, not when it runs.
- The string is read before interpolation, after the lexical normalization above. Quoting follows the POSIX rules for `\`, `'...'` and `"..."`; a command substitution `$(...)` or `` `...` `` is read by the same rules as a script of its own; a parameter expansion `${...}` and an arithmetic expansion `$((...))` are read to their closing brackets and their content is not read; a word beginning with `#` begins a comment that runs to the end of its line. A hole is one opaque part of the word it is written in: escaped (Escaping, above), it can never act as an operator or a quote.
- Reading stops at the first construct whose meaning depends on the shell dialect or on a value, and nothing after it is checked:
  - a raw hole `#!{e}`, which the shell parses;
  - a reserved word in command position: `if`, `then`, `else`, `elif`, `fi`, `do`, `done`, `case`, `esac`, `while`, `until`, `for`, `{`, `}`, `!`, `[[`, `]]`, `function`, `select`, `time`, `coproc`;
  - a here-document (`<<`), process substitution (`<(` or `>(`), `|&`, and ANSI-C quoting `$'...'`;
  - a `(` that does not begin a command, as in a function definition `f()` or an array assignment `a=(...)`;
  - a hole inside a comment, which may hold a newline that ends it.
- Before that point, each of the following is an error:
  - a quoted region, command substitution, parameter expansion, arithmetic expansion or group that is not closed before the end of the string;
  - a `)` that closes nothing;
  - an operator (`&&`, `||`, `|`, `;`, `&`) with no command before it, including two operators in a row; `;;`, which ends a clause of a `case` command and is read only after `case`, which stops reading;
  - `&&`, `||` or `|` with no command after it. A newline may come between the operator and the command;
  - a redirection operator (`<`, `>`, `>>`, `<&`, `>&`, `<>`, `>|`) with no word after it;
  - a group `( )` that contains no command;
  - a newline that ends a command, as one written between two commands of a braced command string. The shell would run them one after the other, and `$` checks the exit code of the last one only, so a failure of the first would go unnoticed. A newline is well formed where the shell reads it as continuing the list: after `&&`, `||` or `|`, and where no command has begun, after `;`, `&` or `(`. Commands that depend on each other are joined with `&&`, or written as commands of their own;
  - `|>` or `<|`, lask's application operators (6.2), which the shell would read as a pipe and a redirection, as `uname -s |> trim` would be read as `uname -s | > trim`. The diagnostic suggests the braced form, `${uname -s} |> trim`. Written apart, as `| >`, they are the shell's operators and are not reported.
- A command consisting only of assignments or redirections is a command, as in the shell: `FOO=1` and `> out.txt` are well formed. A trailing `;` or `&` ends a list and is well formed.
- Examples: `$[#local] make &&`, `$[#local] cat >`, `$[#local] echo "unterminated` and `$[#local] | grep x` are `E-TYPE-COMMAND-SYNTAX`. `$[#local] for f in *.go; do gofmt -l $f; done`, `$[#local] echo #!{flags} &&` and `$[#local] echo hi # it's` are not, because reading stops at `for`, at the raw hole, and at the comment.

Environment specification rules:

- `Environment` is a basic type defined in 4.1, and the responsibilities of execution environments are defined in Chapter 10.
- `env` is an expression of type `Runnable`: an `Environment`, which conforms to it (4.4), or a runnable. It is usually written as an environment expression (6.7) — `#local`, an image reference such as `#alpine:3.20`, a recipe such as `#./images/build/Dockerfile`, or any of these with run options, `#alpine:3.20{ memory: "4g" }` — but any expression of either type (a variable reference, a call, etc.) can be placed there.
- If resolution of `env` fails, it is a pre-execution error.
- When an environment specification is present it is the environment, and dispatch is not performed whatever the command string contains. When it is absent the environment is the one dispatch selects (10.9), and its absence is a static error when dispatch selects none. There is no default execution environment (10.1).
- Whitespace after `$` is not significant. The command string begins immediately after `$`, after the stream specifier, or after the closing `]`, and its leading whitespace is removed, so `$go test` and `$ go test` are the same expression, and `${go test}` and `$ { go test }` are too. Only a stream specifier and an environment specification may follow `$` without intervening whitespace.
- Detailed environment resolution rules and responsibilities follow Chapter 10.

Typing rules:

- `run` is typed as `Function<Runnable, String, CommandResult>` (7.5).
- As a result of the desugaring, the expression type of `$ ...`, `$1 ...`, and `$2 ...` is `String`, and the expression type of `$* ...` is `CommandResult`.
- If `env` does not conform to `Runnable`, it is a type error.
- The interpolation `#{e}`, and the raw hole `#!{e}`, must be of a stringifiable type. If it cannot be stringified, it is a static error (`E-TYPE-BOUND`).
- The stringifiable types are `String`, `Number`, `Bool`, `Any`, a union all of whose members are stringifiable, and a type parameter whose bound entails `stringifiable` (4.4). This is the named bound `stringifiable` (4.2). Every other type, `Null` included, is not stringifiable, and `to_string` (15.3) accepts exactly the same set. `String | Null` is therefore **not** stringifiable: a value that may be absent cannot be interpolated into a command, and must be resolved by `case` (6.4) or `cast` (15.8) first. `Any` is stringifiable statically and may still fail at runtime (15.3), because its content is unknown until then.

Evaluation rules:

- Evaluation follows the rules for the desugared expression (8.3, 8.7). The command string (including interpolations, evaluated left to right) is fixed first, and then `env` is evaluated.
- `$* ...` returns a `CommandResult` after the command completes, regardless of the exit code.
- `$ ...` (`$1 ...`) and `$2 ...` return the contents of the selected stream when the exit code is `0`. When it is nonzero, the `fail` of the expanded form causes a failure, and an `Error` value (`code` = the command's exit code, `message` = the contents of standard error output) can be caught by `try`/`catch` (6.9). If not caught, the command's exit code becomes the process exit code as is (8.10, 11.3).
- The handling of standard input, standard output, and standard error follows the input/output contract of Chapter 9.

Notes on security and portability:

- When embedding interpolated values into a command, the implementation should provide a safe escaping strategy.
- Shell dialect differences are execution-environment dependent; the specification prescribes only the evaluation procedure of the command string.

Examples:

```lask
show_version() = do {
  v = $[#local] git --version
  v
}

build_in_docker(env: Environment) = do {
  out = $[env] sh -lc 'echo inside-container'
  out
}

show_in_fixed_image() =
  $[#alpine:3.20] uname -a

// golangci-lint is registered as a command word, so the environment is
// supplied by dispatch (10.9).
command { "golangci-lint" } on #golangci/golangci-lint:v1.64.8

lint(): String = do {
  r = $* golangci-lint run
  if (r.code == 0) { "clean" } else { r.stdout }
}

// A braced command ends at its closing brace, so the expression goes on
// after it on the same line, and its command string may span lines
// where the shell continues the command.
kernel(): String = $[#local]{ uname -s } |> trim

versions(): Array<String> = map(["go", "node"], \(t: String) -> $[#local]{ #{t} --version } |> trim)

largest(--dir = "."): String = $[#local]{
  du -s #{dir}/* |
    sort -n |
    tail -n 1
} |> trim
```

### 6.7 Environment Expressions

```ebnf
EnvExpr     = env_head [ EnvArgList ] [ RunOptions ] .
EnvArgList  = "(" [ EnvArgument { "," EnvArgument } ] ")" .
EnvArgument = lower_id "=" Expression .
RunOptions  = "{" [ RunOption { "," RunOption } ] "}" .
RunOption   = lower_id ":" Expression .
```

An environment expression names a command execution target (Chapter 10). Its head names the target: the host, an image in a registry, or a recipe that builds an image. The optional argument list in parentheses gives the **image options** that decide which image it is (10.2); the expression without braces is of type `Environment`. The optional list in braces gives the **run options** that decide how it runs, and makes it a `Runnable` (4.1): it is sugar for `runnable` (15.5).

Heads:

- `#local`: local execution on the host (the `local` profile of 10.2). It takes neither list.
- `#./path`: a **recipe**. A head whose body begins with `.` is a path, relative to the directory of the module the expression is written in, naming the Dockerfile the image is built from (the recipe form of 10.2). Example: `#./images/build/Dockerfile`.
- `#reference`: a **registry reference**. Any other head is a reference to an image in a registry, with an optional registry, tag or digest (the registry-reference form of 10.2). Examples: `#alpine:3.20`, `#ghcr.io/astral-sh/ruff:0.15.1`, `#ubuntu@sha256:9cee...`.

The head is the only place an image is named. No string, variable, argument or other expression can name one, so the images a program uses are those written as heads in its source files, and are known by reading them (10.3).

Syntax rules:

- `env_head` is the lexical token defined in 3.3.
- The opening `(` of `EnvArgList` must be placed immediately after `env_head`, and the opening `{` of `RunOptions` immediately after `env_head` or after the closing `)` of `EnvArgList`, without intervening whitespace. A `(` or `{` with intervening whitespace is not part of the environment expression.
- Every argument is named. A positional argument is a static error (`E-TYPE-ENV-CONSTRUCT`).
- `EnvArgList` takes the image options of the head's form (10.2): `platform` for either form, and `context` and `build_args` for a recipe. Each is given as a string literal containing no interpolation (`build_args`: a table of such literals), since it is read without evaluating the program (10.3). A run option, an unknown name, a duplicate, or a value that is not such a literal is a static error (`E-TYPE-ENV-CONSTRUCT`).
- `RunOptions` takes the run options of 10.2, by the same names as the keyword parameters of `runnable`. A run option takes any expression of its type, including a function's parameters and values read from outside the program (15.9). An image option, an unknown name or a duplicate is a static error (`E-TYPE-ENV-CONSTRUCT`). A key is a `lower_id`; the braces are not an object literal and build no value of their own.
- `#local` with either list, even an empty one, is a static error (`E-TYPE-ENV-CONSTRUCT`).
- A Docker image whose reference is `local` is written with its namespace, `#library/local`.
- Environment profile names such as `local` / `container` are not reserved words. In positions without `#`, they can be used as ordinary identifiers. `#docker` is the registry reference to the image `docker`.
- Because `env_char` includes `.`, an accessor `.` cannot follow immediately after `env_head` (it is absorbed into the token). If processing is needed, first bind it to a variable.

Desugaring rules:

- `#head(image options){ k1: e1, ..., kn: en }` is syntactic sugar for `runnable(#head(image options), k1 = e1, ..., kn = en)` (15.5). It refers to the built-in `runnable` whatever the name `runnable` is bound to in scope (7.6).
- The sugar is available on a head only. Run options for an environment held in a variable are given with `runnable(e, ...)`.

Typing rules:

- An `EnvExpr` without `RunOptions` is of type `Environment`; one with `RunOptions` is of type `Runnable`.
- Arguments are checked against the options of 10.2 using the call consistency of 7.5 (type conformance) and the rules of this section.

Evaluation rules:

- Argument expressions are evaluated left to right in written order.
- The evaluation result is a value consisting of the profile, the image the head names with its image options, and, for a runnable, the run options given (8.8). Runtime environment resolution follows 10.4.
- If evaluation of an argument expression fails, the whole environment expression fails.

Examples:

```lask
e1 = #local
e2 = #alpine:3.20
e3 = #alpine:3.20{ memory: "4g", env: { "TOKEN": get_env("TOKEN") } }
e4 = #ubuntu@sha256:9cee2b382fe2412cd77d5d437d15a93da8de373813621f2e4d406e3df0cf0e7c
e5 = #./infra/Dockerfile(context = ".", build_args = { "GO_VERSION": "1.25" })
e6 = #node:24.21.0-alpine3.24(platform = "linux/amd64"){ memory: "2g" }

// A function that lets its caller choose the image, and says how to run it.
python(--image: Environment = #python:3.12.14-alpine3.24, --index_url: String | Null = null): Runnable =
  runnable(image, env = { "PYTHONUNBUFFERED": "1", "PIP_INDEX_URL": index_url })

e7 = python(image = #python:3.13.2-alpine3.24)

run_in(env: Runnable): String =
  $[env] uname -a
```

### 6.8 Accessor Expressions

```ebnf
AccessorExpr = PrimaryExpr "." lower_id | PrimaryExpr "[" Expression "]" .
```

An accessor expression denotes field reference on a record (`.`) and index reference on arrays and maps (`[...]`).

Distinction from module namespace references:

- In the form `m.symbol`, when the leading `m` resolves as a namespace name of a namespace import (Chapter 5), the whole expression is handled as name resolution (the fourth priority of 7.2) and is not an accessor expression.
- If a local binding with the same name as the namespace name exists, the priority order of 7.2 applies (the local binding takes precedence, in which case it is type-checked as a field access).
- Any other `.` is interpreted as a field access.

Typing rules for field access:

- `e.f` is well-typed only when the type of `e` is `Record<..., f: T, ...>` (a record type having the field `f`), and the type of the expression is `T`. Where the field is optional (`f?: T`, 4.2), the type of the expression is `T | Null`: an absent key reads as null, which is what keeps field access from failing.
- If the target record type does not have the field `f`, or if the target's type is other than `Record` (including `Map`, `Any`, and a union), it is a static error (`E-TYPE-ACCESS`). A value of type `Any` or of a union type is referenced after moving to a concrete type, with `cast` (15.8) or by narrowing with `case` (6.4) — and that holds for a union even when every member of it has the field.
- Only field names in identifier form (`lower_id`) can be referenced with `.f`. Field names not conforming to `lower_id` (4.2) are referenced with a string-literal index (described below).
- Value retrieval from a `Map` uses `[...]` or `get` (15.4). Because the field set of a `Record` is statically fixed (4.4) and an absent optional key reads as null, field access does not fail at runtime.

Typing rules for index access:

- `e[i]` is well-typed when `e: Array<T>` and `i: Number`, and the type of the expression is `T`. Indexing is zero-based.
- `e[k]` is well-typed when `e: Map<K, T>` and `k: K`, and the type of the expression is `T`.
- `e[k]` is also well-typed when the type of `e` is `Record<...>` and `k` is a string literal containing no interpolation whose string matches a field name; the type of the expression is that field's type. `e.f` and `e["f"]` refer to the same field.
- An index expression on a record other than a string literal, and a string literal that does not match any field name, are static errors (`E-TYPE-ACCESS`) (because the key set is statically fixed; use `Map` for dynamic keys).
- Any other combination of target type and index type is a static error (`E-TYPE-ACCESS`).

Evaluation rules:

- The evaluation procedure and failure contract (runtime errors for out-of-range indices and absent keys) are defined in 8.9.
- `m[k]` has the same failure contract as `get(m, k)`.

Examples:

```lask
user = { name: "alice", age: 20 }
userName = user.name

xs = [10, 20, 30]
first = xs[0]

envMap: Map<String, String> = { "APP_ENV": "prod" }
appEnv = envMap["APP_ENV"]

hdrs = { "X-Api-Key": "secret" }
apiKey = hdrs["X-Api-Key"]
```

### 6.9 Error Handling Expressions

```ebnf
TryExpr       = "try" Block ( CatchClause [ FinallyClause ] | FinallyClause ) .
CatchClause   = "catch" "(" lower_id ")" Block .
FinallyClause = "finally" Block .
```

An error handling expression is an expression that catches failures during evaluation (runtime errors and external I/O errors) and joins to an alternative computation. Semantically `catch` is handled by normalization to the core functions `recover` and `fail`, and `finally` has an evaluation rule of its own (8.10), because it also runs when its body is abandoned, which is not a failure.

The `Error` type:

- `type Error = Record<code: Number, message: String>` is defined as a built-in type alias. `Error` must not be overridden by user-defined type aliases or value declarations.
- `code` denotes an exit code and `message` a human-readable message. The mapping from failures to `Error` values (including the carrying over of a command's exit code and standard error) is defined in 8.10.

Definitions as functions:

- `recover` is a core function that receives a body function and a handler function, catches failures of the body, and joins to the handler.
- `fail` is a core function that receives an `Error` value and raises that failure. It is used for re-raising within a handler and for raising user-defined errors.
- `error` is a helper function for constructing error values (15.7).

Here `recover` and `fail` are core functions, which `try` refers to whatever those names are bound to in scope (7.6).

Desugaring rules:

- `try B catch (e) H` is syntactic sugar for `recover(\() -> do { B }, \(e) -> do { H })`.
- `try B finally F` is not an expansion through `recover`: it is evaluated by the rule of 8.10, which evaluates `F` exactly once whether `B` succeeds, fails, or is abandoned (8.7). On the success and the failure path it behaves as `do { v = recover(\() -> do { B }, \(e) -> do { F; fail(e) }); F; v }` would; the abandonment path has no such expansion, since abandoning a body is not a failure `recover` could catch.
- `try B catch (e) H finally F` is equivalent to `try (try B catch (e) H) finally F` (`catch` is applied first, and `finally` is applied to the whole).

Typing rules:

- `recover` is typed as `Function<Function<T>, Function<Error, T>, T>`.
- `fail` is typed as `Function<Error, T>`. The return type `T` is instantiated from the context's expected type (4.4).
- A `TryExpr` with `catch` is well-typed only when the types of the body block and the `catch` block are the same `T`, and the type of the whole expression is `T`; or, with no expected type, when they differ only as the joins of 4.3 allow, whose result is the type of the whole expression.
- The `e` of `catch (e)` is in effect only inside the `catch` block, with type `Error`.
- The type of the `finally` block is arbitrary, and its value is discarded. The expression type of `try B finally F` is the type of the body block.

Catch rules:

- The targets of catching are runtime errors and external I/O errors that occur during evaluation of the body block. Syntax and static errors are detected before evaluation and are therefore not targets.
- A failure that occurs inside a `catch` block or a `finally` block is not caught by the same `TryExpr` and propagates outward.
- An abandonment (8.7) is not a failure, and no `catch` block sees it, so that a `try` inside a `timeout` cannot keep the body from being abandoned. Every `finally` block of the abandoned body runs (8.10).
- When `TryExpr`s are nested, the innermost `TryExpr` catches first.

Examples:

```lask
build(): String = do {
  out = try {
    $[#local] make build
  } catch (e) {
    if (e.code == 2) {
      $[#local] make clean
      $[#local] make build
    } else {
      fail(e)
    }
  } finally {
    $[#local] rm -rf ./tmp
  }
  out
}
```

### 6.10 Secret Bindings

```ebnf
(* !! attaches to the name in ValueDecl (5), PositionalParameter, and
   KeywordParameter (6.1). It is not a standalone production. *)
```

A secret binding is a `ValueDecl` (5), `BindStmt` (6.5), positional parameter, or keyword parameter (6.1) whose name is marked `!!`. It declares that whatever value ends up bound to that name must be masked out of what is written to stderr — logs, execution events and error diagnostics — wherever it later appears, per the sensitive-information protection contract of 12.8.

Semantics:

- `!!` is a single lexeme that appears only as the secret marker of a binding and after the `where` of an assumed refinement (4.7), and is not interpreted as a sequence of the operator `!` (mirroring the rule for `--` in 6.1). Consequently `!!e` is not a double negation; write `! !e` for that.

- As a secret marker, `!!` carries no meaning in the static type system. `a!!: String` gives `a` the type `String`, exactly as `a: String` would; there is no distinct "secret" type, and secrecy is not part of any function type or unified during type checking.
- `!!` is a marker on the *binding*, evaluated as a side effect when the value is bound: for a `ValueDecl` or `BindStmt`, at evaluation of its right-hand side; for a parameter, at argument binding (8.3), regardless of whether the bound value came from a caller-supplied argument or a keyword parameter's default-value expression.
- The effect of binding a value to a `!!`-marked name is to register that value with the masking mechanism of 12.8. Registration is by value, not by name or source: once a value is registered, every future occurrence of that exact value in observation data is masked, however it got there (12.8).

Desugaring rules:

- `!!` is syntactic sugar for wrapping the bound expression with the core function `mark_secret` (15.9):
  ```lask fragment
  a!!: String = e
  (* is equivalent to *)
  a: String = mark_secret(e)
  ```
- A `!!`-marked parameter is equivalent to an unmarked parameter of the same kind, with an assignment prepended to the function body that rebinds the parameter through `mark_secret`:
  ```lask fragment
  f(x!!: String) = body
  (* is equivalent to *)
  f(x: String) = do { x = mark_secret(x); body }
  ```
  The same transform applies to a `!!`-marked keyword parameter, after default-value completion (8.3).
- `mark_secret` is a core function (15.9). `!!` refers to the built-in `mark_secret` whatever that name is bound to in scope (7.6).

Typing rules:

- `!!` is permitted only where the declared or inferred type is `String` or `String | Null`. A `!!` marker on a name of any other type is a static error (`E-TYPE-SECRET-NON-STRING`).
- A secret that may be absent is registered only when it is present. When the value is `null`, nothing is registered: an absent secret has no text to mask, and in particular the text an absent value would print as is never registered, so it is never masked wherever else it appears in a log. This lets a secret parameter default to `null` and say "not given" the way any other optional parameter does, and lets a credential be read with `find_env` (15.9) when the variable may be unset.

Scope of the masking effect:

- Masking (12.8) applies only to what the implementation writes to stderr: the execution and command execution logs (12.2, 12.3), execution events (12.6), and error diagnostics (14.3).
- Masking never applies to a `CommandResult`'s `stdout` / `stderr` (8.7) or to a function's return value or a caught error value as observed by the running program (a `!!`-marked value flows through ordinary evaluation unchanged). In particular, `eval`'s primary result on stdout (9.5, 11.3) is never masked: if a program's return value is derived from a secret binding, outputting it faithfully is the whole point of that program, and the primary-result contract of 11.3 takes precedence.
- The matching rule is exact-value substring matching (12.8), not static or dynamic taint tracking through the type system. Where a secret is passed is tracked statically, separately from masking and with no effect on it (Secret flow, 10.11). A transformation that changes the value's character sequence (e.g. `to_upper`, `replace`, slicing, encoding) breaks the match for the transformed result; a transformation that only embeds the value unchanged inside a larger string (e.g. `concat`, string interpolation) does not.
- A variadic parameter cannot be marked `!!` (6.1).

Examples:

```lask
deploy(
  // `region` is not sensitive, so it stays readable in the log even
  // though it is read the same way as the key below.
  --region: String = get_env("AWS_DEFAULT_REGION"),
  --secret_key!!: String = get_env("AWS_SECRET_ACCESS_KEY")
) = do {
  // `secret_key` is masked in the log, whether it came from the default
  // expression or was supplied directly as `lask run deploy --secret_key ...`.
  // It is given to the container as the variable the CLI reads itself:
  // written into the command, it would be an argument of the program the
  // command runs, which the host's process list shows (W-SECRET-COMMAND-LINE).
  aws = #amazon/aws-cli:2.31.9{ env: { "AWS_SECRET_ACCESS_KEY": secret_key } }
  $[aws] aws sts get-caller-identity --region #{region}
}
```

## 7. Static Semantics

This chapter defines the semantics that can be verified before execution.

Static verification is performed in the following order.

1. Module dependency resolution (including cycle detection)
2. Top-level symbol table construction
3. Name resolution
4. Type annotation consistency and type inference
5. Call consistency checking

### 7.1 Verification Context

Static verification uses the following three kinds of environments.

- Module environment `M`: the set of import-resolved modules
- Type environment `Δ`: type aliases and type name resolution information
- Value environment `Γ`: type bindings of variables, functions, and parameters

Type judgments are written in the form `Γ ⊢ e : T`.

### 7.2 Name Resolution Order

Identifiers are resolved in the following order of precedence.

1. Innermost local bindings (lambda parameters, `do` bindings, `for` iteration variables)
2. Top-level declarations of the current module
3. Symbols brought in by named imports (under their renamed names)
4. `namespace.symbol` references of namespace imports
5. Symbols of the built-in library (Chapter 15) and the reserved identifier `stdin` (9.3)

Resolution rules:

- If multiple candidates exist at the same precedence level, it is an ambiguous reference error.
- If no candidate exists at any precedence level, it is an undefined reference error.
- Reserved words must not be bound as identifiers.
- Symbols of the built-in library are resolved at the lowest level (fifth precedence), so a user-defined symbol of the same name always takes priority (shadowing; 15.1).
- A built-in symbol, core functions included, may be shadowed at any of the first through fourth precedence levels. Syntactic sugar is not affected: it refers to the built-ins it is normalized to directly (7.6). Only `stdin` (9.3), a reserved identifier, must not be declared or bound at any of the first through fourth precedence levels; a violation is a duplicate definition error (`E-NAME-DUPLICATE`).

### 7.3 Scope and Shadowing

Scope rules:

- Lambda parameters are valid only within the lambda body.
- A `BindStmt` or a `FunctionStmt` in a `do` is valid within the same block for the statements that follow the declaring statement, and not in its own right-hand side.
- Bindings inside `if` / `for` / `try` blocks, and inside the body of a `case` arm, do not leak outward.
- The name that the normalization of a `case` scrutinee (6.4) binds is fresh: it is visible to no expression written in the source, and shadows nothing.
- When a `case` narrows a scrutinee written as a plain local name (6.4), the narrowed name is a binding of the arm body. It shadows the outer binding of the same name within that body only, and the outer binding is unaffected in every other arm and after the expression. This is ordinary shadowing under the rules below, not a rebinding in the same scope.
- The `x` in `for (x: xs)` is valid only within the iteration body.
- The `e` in `catch (e)` is valid only within the `catch` block.

Shadowing rules:

- Hiding a same-named binding of an outer scope from an inner scope is permitted.
- Rebinding the same name within the same scope is a duplicate definition error.
- At the top level, value declarations and function declarations of the same name must not be duplicated.

### 7.4 Integration of Type Annotations and Inference

The relationship between type annotations and inference is as follows.

- If an annotation is present, verification uses the annotated type as the expected type.
- If no annotation is present, the type is inferred by the rules of 4.3.
- If the inferred type does not conform (4.4) to the annotated type, it is a type mismatch error.

Supplementary rules:

- A `NamedType` is expanded to its `TypeAliasDecl` before checking, substituting its type arguments for the alias's parameters where it has them (4.2).
- An `upper_id` that is a type parameter of the enclosing declaration is not expanded. Within the body it stands for itself (4.4); at a call it is instantiated.
- Because overloading is not permitted, one symbol has only one function type.
- `Any` is broadly accepted on the receiving side (any type conforms to `Any`), but the transition from `Any` to a concrete type can only be performed by a runtime type check: `cast` (15.8), or the type dispatch of `case` (6.4) (4.4).

### 7.5 Call Consistency

A call `f(a1, ..., an)` is typable only when `f` resolves to `Function<T1, ..., Tm, R>`.

Declaration parameter information:

- The parameters of a function declaration or lambda expression consist of positional parameters (all required; let their count be `m`), at most one variadic parameter, and a set of keyword parameters (name, type, and a default-value expression, which a required keyword parameter does not have) (6.1).
- Only positional parameters (and the array type of the variadic parameter) appear in the type argument sequence of the function type `Function<T1, ..., Tm, R>`. Parameter names, keyword parameters, and variadicity are not included in the function type; they are retained as static information attached to the declaration (declaration parameter information). Keyword binding, default-value completion, and variadic collection all depend on this information and are available only when the callee can be statically resolved to a declaration.

Verification items (argument binding):

- When `f` statically resolves to a function declaration or lambda expression, arguments are bound to parameters by the following procedure.
  1. Positional arguments are bound to the positional parameters in declaration order, from the front. If there are fewer than `m` positional arguments, it is `E-TYPE-ARITY`.
  2. Positional arguments beyond `m` are collected in written order into a single array and bound if a variadic parameter exists (variadic collection); otherwise it is `E-TYPE-ARITY`. If there are zero positional arguments corresponding to the variadic parameter, an empty array is bound.
  3. Keyword arguments are bound to keyword parameters whose names match. Unknown names, name-based specification of positional or variadic parameters, and duplicate bindings are `E-TYPE-KEYWORD` (6.1).
  4. Keyword parameters left unbound are completed at call time with their default-value expressions according to the rules of 8.3 (default-value completion). A required keyword parameter left unbound is `E-TYPE-KEYWORD` (6.1).
- When `f` resolves only as a value of function type (application to a function-typed parameter, application of the result of evaluating an expression, values with only a `Function<...>` annotation, etc.), the declaration parameter information cannot be referenced, so only positional arguments are permitted and all positional parameters must be given explicitly (`n = m`). Use of keyword arguments is `E-TYPE-KEYWORD`, and all keyword parameters are completed with their defaults. A function with a required keyword parameter never becomes such a value (6.1).

Verification items (types and result):

- Each bound argument must conform to the type `Ti` of its corresponding parameter position.
- The result type `R` must be passable to subsequent expressions.

Consistency of helper functions (normalization targets of syntactic sugar):

- `spawn`: `Function<Function<T>, AsyncHandle<T>>`
- `await`: `Function<AsyncHandle<T>, T>`
- `choose`: `Function<Bool, Function<T>, Function<T>, T>`
- `map`: `Function<Array<T>, Function<T, U>, Array<U>>`
- `filter`: `Function<Array<T>, Function<T, Bool>, Array<T>>`
- `reduce`: `Function<Array<T>, U, Function<U, T, U>, U>`
- `for_each`: `Function<Array<T>, Function<T, U>, Void>`
- `recover`: `Function<Function<T>, Function<Error, T>, T>`
- `fail`: `Function<Error, T>`
- `run`: `Function<Runnable, String, CommandResult>`

Type variables in signatures (`T`, `U`, etc.) are instantiated and checked per call according to the polymorphism rules of 4.4. This applies to a call of a declaration that declares type parameters exactly as it does to a built-in: the argument binding of this section is unchanged, and each bound argument is checked against its parameter type with the instantiation applied. Keyword parameters and variadic collection are unaffected by instantiation, being declaration parameter information rather than part of the function type.

Where a variadic parameter's element type is a type parameter, the first collected argument determines it and the remaining ones are checked against it. A union is never inferred (4.3), so mixed arguments require the union to be written — on the declaration (`...xs: Array<String | Number>`) or as the expected type of the call.

`async` / `if` / `case` / `for` / `$ ...` are statically verified as sugar over the helper functions above. `await e` is verified as an application of the core function `await`.

Consistency of environment expressions:

- The image options of an environment expression `#head(...)` and the run options of `runnable(e, ...)` and its sugar `#head{...}` (6.7, 15.5) are named arguments bound to the options of 10.2 by name, and each is checked for type conformance against its option. An option left unbound is not completed with a value: it stays unset.
- `runnable` resolves statically as a built-in, so its run options are always available as keyword arguments. Called as a function value, it takes its environment alone (positional only, as above), and gives no run option.
- Violations concerning these arguments (a positional argument where a name is required, an unknown name, a duplicate binding, an image option given to `runnable` or an image option not given as a literal, a run option in a head's parentheses) are reported as `E-TYPE-ENV-CONSTRUCT` (7.7).

### 7.6 Static Expansion Order of Syntactic Sugar

The expansion order during static verification is as follows.

1. `async e` -> `spawn(\() -> e)`
2. `await e` -> core function application `await(e)` (normalization of the parenthesis-omitted form)
3. `c ? a : b` -> `if (c) { a } else { b }` (6.2)
4. `if (c) { ... } else { ... }` -> `choose(c, \() -> do { ... }, \() -> do { ... })`; without `else`, the false branch is `\() -> null`, or `\() -> do {}` for a `Void` block (6.4)
5. `case (e) { ... }` / `case { ... }` -> nested `choose` (6.4); the scrutinee form first binds the scrutinee to a fresh name, and an arm with a type head expands to a runtime type test, with the narrowing rebinding of 6.4 inside the branch function
6. `for (x: xs) { ... }` -> `map(xs, \(x) -> do { ... })` (or `for_each(xs, \(x) -> do { ... })` when the type of the body block is `Void`; 6.4)
7. `try ... catch (...) { ... }` -> an expression using `recover` (6.9); `finally { ... }` stays a core expression of its own (8.10)
8. Sequential-execution expansion of `do { ... }`
9. Classification of environment heads into the `local`, registry-reference and recipe forms, and expansion of `#head{...}` -> `runnable(#head, ...)` (6.7)
10. Dispatch of command execution expressions with no environment specification (10.9), determining the environment of each from its command string
11. Command sugar expansion of `$ cmd` / `$[env] cmd`

Type checking is performed on the core expressions after expansion. The meaning of the expansion result must be equivalent to that of the original syntax.

Expansion is hygienic. Every core function an expansion produces (`spawn`, `choose`, `map`, `for_each`, `recover`, `fail`, `run`, `runnable`, `mark_secret`, and the others this chapter names) is the built-in itself, whatever that name is bound to where the sugar is written: a user definition of the same name shadows the built-in for references written in the source (7.2), and never for the sugar. A fresh name an expansion binds is one no source program can write, so it captures nothing and shadows nothing. Adding a form of sugar therefore never changes the meaning of a program that already uses its target's name.

Two expansions are type-directed, and every other expansion is purely syntactic.

- The choice of expansion target in step 6 (`map` / `for_each`) depends on the type of the body block. Implementations must type the body block first and determine the expansion target from that result.
- The expansion of a `case` arm in step 5 depends on the type of the scrutinee: whether a head is a value head or a type head is syntactic, but the narrowing rebinding a type head or a `null` head introduces (6.4) is determined by the scrutinee's type. Implementations must type the scrutinee first.

### 7.7 Static Errors

The errors static verification reports are the codes of the classes syntax and static in the table of 14.2.

Error diagnostics include at least the following.

- Error code
- Location information (line and column, or span)
- Expected type and actual type (where applicable)
- Resolution candidates (for ambiguous references)

## 8. Dynamic Semantics

This chapter defines the evaluation order of expressions and their runtime meaning.

Dynamic semantics is defined over the core expressions statically expanded in 7.6. An evaluation result is either a "success value" or a "failure".

### 8.1 Evaluation Relation

The evaluation relation is written as follows.

- `⟨ρ, A, e⟩ ⇓ v`: under environment `ρ` and asynchronous state `A`, expression `e` evaluates to value `v`.
- `⟨ρ, A, e⟩ ⇑ err`: under environment `ρ` and asynchronous state `A`, expression `e` stops with failure `err`.

Here `ρ` is the value binding environment and `A` is the set of `AsyncHandle` states (running, success, failure).

Principles of evaluation order:

- Function arguments are evaluated from left to right.
- Array and record elements are also evaluated from left to right.
- Short-circuit operations (`&&`, `||`) follow the rules of 6.2.

### 8.2 Values and Closures

Runtime values include at least the following.

- Basic values (`Number`, `String`, `Bool`, `Null`)
- Environment values `Environment` (an environment kind and a normalized parameter set)
- Array values, map values, record values
- Function closures (a lambda body and its definition-time environment)
- Asynchronous handle values `AsyncHandle<T>`

Function values evaluate to closures, and free variables are bound in the definition-time environment.

### 8.3 Function Application

The evaluation procedure for `f(a1, ..., an)` is as follows.

1. Evaluate `f` and confirm that it is a function closure.
2. Evaluate the arguments from left to right in written order (positional arguments, followed by keyword arguments in written order).
3. Bind positional arguments to the positional parameters in declaration order, bind those exceeding the number of positional parameters as array elements of the variadic parameter (preserving evaluation order), and bind keyword arguments to keyword parameters whose names match (7.5). When `f` is called only as a function value, nothing is collected: the array of the variadic parameter is the one positional argument given for it (6.1).
4. The default-value expression of a keyword parameter is evaluated only when the corresponding argument is not given.
5. Check each parameter whose type is refined against its contract (4.7), in declaration order. A value that breaks one fails the call (`E-RUNTIME-REFINEMENT`) before the body is evaluated.
6. Evaluate the function body in the extended environment, check the result against the contract of a refined result type, and return it.

Default argument rules:

- Default-value expressions are evaluated at call time (not at definition time).
- The evaluation environment of a default-value expression includes the previously bound arguments.
- If the evaluation of a default-value expression fails, the entire function call fails.

### 8.4 Sequential Execution of `do`

`do { s1; s2; ...; sn }` is evaluated from top to bottom (the statement separator `;` is synonymous with a newline; see 6.5).

- A `BindStmt` evaluates the right-hand side, binds it to the identifier, and carries the environment forward to subsequent statements.
- An `ExprStmt` evaluates the expression and discards the value (except for the final statement).
- The result of the whole `do` is the evaluation result of the final statement. If it contains no statements, the result is `Void`.
- If an intermediate statement fails, subsequent statements are not evaluated and the whole `do` fails.

### 8.5 Control Structures (Core Functions)

Evaluation of `choose(c, t, f)`:

1. Evaluate `c`.
2. If `c = true`, evaluate only `t()`.
3. If `c = false`, evaluate only `f()`.
4. The unselected branch is not evaluated.

`case` (6.4) has no core function of its own. Its scrutinee form is normalized to a binding of the scrutinee followed by a nested `choose`, so the scrutinee is evaluated once and the rule above governs the rest; its condition form is a nested `choose` directly.

Evaluation of the condition of a type-head arm (6.4):

1. The scrutinee has already been evaluated and bound, so nothing further is evaluated to test a type head.
2. The bound value is checked against the head type by the runtime type check rules of `cast` (15.8). The check yields `true` or `false`; unlike `cast` it neither converts the value nor fails.
3. When the arm is selected and the scrutinee is a narrowed name whose narrowed type calls for the conversion of 6.4, the value bound in the branch is the result of the corresponding `cast`, so that a record value narrowed to `Map<String, T>`, or the reverse, is converted before the body runs. A position of the narrowed type that is a type parameter is converted as `Any` is, passing as it is (6.4). The conversion follows a check that has just succeeded, or, in an `else` arm, a narrowing that leaves one member of the scrutinee's own type, so it cannot fail.

Evaluation of `map(xs, body)`:

1. Evaluate `xs` to obtain an array value.
2. Traverse the elements from left to right, evaluating `body(xi)` for each element `xi`.
3. Collect each result into an array in the same order and return it.
4. If any iteration fails, stop there and the whole expression fails.

Evaluation of `filter(xs, pred)`:

1. Evaluate `xs` to obtain an array value.
2. Traverse the elements from left to right, evaluating `pred(xi)` for each element `xi`.
3. Collect only the elements whose result is `true` into an array in the same order and return it.
4. If any predicate evaluation fails, stop there and the whole expression fails.

Evaluation of `reduce(xs, init, f)`:

1. Evaluate `xs` to obtain an array value.
2. Evaluate `init` as the initial accumulator value.
3. Traverse the elements from left to right, evaluating `f(acc, xi)` for the accumulator `acc` and each element `xi`, and take the result as the new accumulator value.
4. Return the accumulator value after traversal completes. If any application fails, stop there and the whole expression fails.

Evaluation of `for_each(xs, body)`:

1. Evaluate `xs` to obtain an array value.
2. Traverse the elements from left to right, evaluating `body(xi)` for each element `xi` and discarding the result.
3. Return `Void` after traversal completes.
4. If any iteration fails, stop there and the whole expression fails.

### 8.6 Asynchrony (Core Functions)

Evaluation of `spawn(thunk)`:

1. Evaluate `thunk` as a function value.
2. Create a new handle `h` and set `A[h] = running`.
3. Submit `thunk()` for asynchronous execution.
4. Return `h` to the caller immediately.

On asynchronous task completion:

- On normal completion, `A[h] = success(v)`.
- On failure, `A[h] = failure(err)`.

Evaluation of `await(h)`:

1. Evaluate `h`.
2. If `A[h] = running`, wait until completion.
3. If `A[h] = success(v)`, return `v`.
4. If `A[h] = failure(err)`, rethrow `err`.

Multiple `await`s on the same `h` return the same completion result.

At the end of a top-level execution, before its result is output or its failure reported:

1. While some `h` created during the execution has never been passed to `await`, `all`, or `race`, nor cancelled by `timeout` (15.7), wait until `A[h]` is no longer `running`.
2. Report each such `h` as `W-ASYNC-UNAWAITED` (6.3), in the order the handles were created, with its failure if `A[h] = failure(err)`.
3. If the execution itself succeeded and some such `A[h] = failure(err)`, the execution fails with the `err` of the first of them in that order: its exit code is that error's `code` (8.10, 11.3), and `eval` outputs no result. If the execution failed already, its own failure is the one reported as the outcome, and these stay reported by step 2.

### 8.7 Command Execution (Core Function)

Evaluation of `run(env, cmd)`:

1. Evaluate `env`. It is always present: command sugar supplies it from the environment specification or from dispatch (6.6, 10.9), and a direct call must pass it.
2. Evaluate `cmd` to a string (for command sugar containing interpolation, the interpolation expressions are evaluated from left to right and the finalized string is passed).
3. Resolve `env` to an execution environment (10.4).
4. Execute the command synchronously in the resolved environment. During execution, the child process's standard output and standard error are relayed to stderr in real time according to the rules of 12.3 (the relay does not affect the evaluation result).
5. After the command completes, construct and return a `CommandResult` value (6.6). It is a success regardless of the exit code.

Construction rules for `CommandResult`:

- `code`: set to the process's exit code as is. Termination by signal may be mapped according to shell convention (`128 + signal number`).
- `stdout` / `stderr`: set to the whole contents of each stream. Neither is truncated or summarized, however long: a program that reads the output, as `from_json(r.stdout)` does, would otherwise read a value that is not the one the command wrote, and not know it.
- `run` fails only in the case of execution infrastructure failures (environment unresolvable, connection failure, command unable to start, etc.) (external I/O error; Chapter 14).

Error value conversion of failures caused by non-zero exit (carrying over the exit code and standard error output) follows 8.10.

Stopping an abandoned command:

- The evaluation of `run` is **abandoned** when the computation it belongs to is cancelled before the command exits: `race` cancels the computations of the handles that did not finish first, `all` cancels the computations of the other handles once one has failed (15.6), and `timeout` abandons a body that outlives its limit, together with the computations the body started (15.7). A `run` or `eval` stopped by SIGINT or SIGTERM abandons its whole evaluation the same way (11.12).
- An abandoned command is stopped. The process, and every process it started, receive a termination request; whatever remains after an implementation-defined grace period is terminated forcibly. A command running in a container is stopped together with its container, which is removed. A command running in the container of a session (15.5) is stopped without it: its own processes in the container are stopped, and the container and the session's other processes stay. The container runs under an init process unless its environment turns that off (10.2), so the request reaches a command that is not written to handle it.
- The command keeps the process group it was started in, so a command that reads the terminal (a password prompt) and an interrupt from the terminal behave as they would for any child process. The processes to stop are therefore found from the process tree when the command is abandoned, and a process that has left the tree by then (a daemon that detached itself) is not reached.
- An abandoned `run` returns no result. Its command execution log records the command as `killed` in place of the exit line (12.3).
- Abandoning a computation stops its command first and then runs the `finally` blocks it is inside, innermost first (8.10). What cancelled it — `race`, `all` or `timeout` — goes on once those blocks have ended.

### 8.8 Evaluation of Environment Expressions (Core Expression)

An environment expression `#head(image options)` (6.7) is a core expression evaluated by the following procedure.

1. Evaluate the argument expressions from left to right in written order.
2. Return an `Environment` value consisting of the profile (`local` or `container`) and the image the head names, with its image options.
3. If the evaluation of an argument expression fails, the entire environment expression fails.

The sugar `#head(image options){run options}` has been expanded to `runnable(#head(image options), run options)` (7.6). An application of `runnable(e, k1 = e1, ..., kn = en)` (15.5) is evaluated as follows.

1. Evaluate `e` to an `Environment` value, then the run option expressions from left to right in written order.
2. If the profile of `e` is `local` and any run option is set, the application fails (`E-RUNTIME-VALUE`): `local` takes none.
3. Return a `Runnable` value consisting of `e` and the run options given. An option given `null` is not set (10.2).
4. If the evaluation of `e` or of a run option expression fails, the entire application fails.

There is no other way to give run options. `runnable` takes an `Environment`, so the options of a runnable are given once, where it is made, and no rule decides how one set of options combines with another.

Resolution of an environment or runnable value to an execution environment (10.4) is performed not at evaluation time but immediately before command launch by `run`.

Equality comparison:

- `==` / `!=` (6.2) on `Environment` and `Runnable` values is determined by structural equality of the profile, the image with its image options, and the set of run options that are set. An `Environment` and a `Runnable` with no run option set are equal: `#alpine:3.20 == runnable(#alpine:3.20)`, and `#alpine:3.20{ memory: null } == #alpine:3.20`. The order run options are written in is not part of the value (10.2), so it plays no part.
- The session a `with_container` call that starts a container gives its body (15.5) is equal only to itself: not to the environment it was opened on, nor to the session of another call. A call given `#local`, or a session that is open, gives the body that value itself, which compares as it does anywhere else.

### 8.9 Evaluation of Accessor Expressions (Core Expression)

Evaluation of field access `e.f`:

1. Evaluate `e` to obtain a record value.
2. Return the value of field `f`. The existence of the field is guaranteed by static verification (6.8), so no failure occurs at this stage.

Evaluation of index access `e[i]`:

1. Evaluate `e`.
2. Evaluate `i`.
3. If `e` is an array value: if `i` is a non-negative integer less than the number of elements, return the corresponding element. A non-integer, negative number, or out-of-range value is a runtime error (`E-RUNTIME-ACCESS`).
4. If `e` is a map value: if key `i` exists, return the corresponding value. If absent, it is a runtime error (`E-RUNTIME-ACCESS`). The failure contract is identical to that of `get(m, k)` (15.4).
5. If `e` is a record value: the index is restricted to a string literal, and the existence of the field is guaranteed by static verification (6.8), so the value of the corresponding field is returned. No failure occurs at this stage.

If the evaluation of a subexpression fails, the entire accessor expression fails.

### 8.10 Failure Propagation and Recovery

Failure propagation rules:

- If a subexpression fails, the failure propagates to the enclosing expression unless explicitly caught.
- `choose` propagates only the failure of the selected branch.
- `map` / `filter` / `reduce` / `for_each` return the first failure that occurs as the failure of the whole.
- `await` rethrows the corresponding asynchronous failure.
- `recover` catches failures of the body (described later in this section). Failures inside the handler are not caught and propagate.

Error value conversion rules:

When a failure is caught, and when it reaches the top level, the failure is mapped to an `Error` value (6.9) by the following rules.

- Runtime error: `code` is `2` (the same value as the exit code classification of 11.3).
- External I/O error: `code` is `3` (same as above).
- Giving up on waiting: `code` is `124`, the exit status of GNU `timeout`, for both a `timeout` whose limit passed and an `until` whose delays ran out (15.7). Neither is a failure of the program being waited for, so neither takes the runtime error code `2`, and a handler can tell the two cases apart from other failures by the code alone.
- Failure via `fail(err)`: the given `err` is used as is. Failures arising from non-zero exits of the command execution expressions `$`, `$1`, and `$2` fall under this case; by the sugar expansion (6.6), `code` = the command's exit code and `message` = the contents of standard error output (signal mapping and capture limits follow the `CommandResult` construction rules of 8.7).
- Secret information contained in `message` is masked or removed according to the rules of 12.8.

Evaluation of `recover(body, handler)`:

1. Evaluate `body()`.
2. If it succeeds, return its value. `handler` is not evaluated.
3. If it fails, map the failure to an `Error` value `err`, evaluate `handler(err)`, and return its result.
4. Failures during the evaluation of `handler` are not caught by this `recover` and propagate outward.

Evaluation of `try B finally F` (6.9):

1. Evaluate `B`.
2. If it succeeds with `v`, evaluate `F`, and return `v`. A failure of `F` propagates.
3. If it fails, evaluate `F`, and propagate the failure of `B`. A failure of `F` propagates in its place.
4. If it is abandoned (8.7), the command it is running has been stopped. Evaluate `F`, and let the abandonment go on to what caused it. `F` is not abandoned by that same cause: a `timeout` whose limit passed waits for `F` to end before it fails, so a body with a long `finally` returns after its limit. Something further out, such as an enclosing `timeout`, may still abandon `F`. A failure of `F` here does not propagate, since the outcome is decided by what abandoned the body (a `timeout`'s code `124`, or the result of `race` or `all`); it is written to the execution log (12.2), naming its code and message.
5. A `catch` block is not evaluated for an abandonment (6.9). `F` is evaluated exactly once on every path. A `finally` block that is already running when its body is abandoned is part of what is abandoned, and is not started again.

Evaluation of `fail(err)`:

1. Evaluate `err` to obtain an `Error` value.
2. Raise a failure carrying that `Error` value.

Termination rules for uncaught failures:

- A failure that propagates to the top level (the outermost shell of the evaluation started by the CLI) is converted to an `Error` value and terminates the process. The process exit code is the `code` of the `Error` value (11.3, 14.8).
- When reflecting into the exit code, if `code` is not an integer between 1 and 255 (0, negative, non-integer, or greater than 255), it is normalized to `1`. The `Error` value itself is not modified.
- Error diagnostic output to stderr follows Chapter 14.

## 9. Standard I/O and Data Flow

This chapter defines standard input, standard output, standard error, and data passing between functions.

### 9.1 I/O Channel Model

The Lask runtime must distinguish and handle at least the following three channels.

- Standard input (stdin): input data received from the outside before execution starts
- Standard output (stdout): the channel for outputting evaluation results (`eval`; 9.5)
- Standard error (stderr): the channel for outputting diagnostic and failure information

Channel separation rules:

- Implementations must logically separate stdout and stderr.
- The main result must be output to stdout, and diagnostic information must be output to stderr.
- Child process output obtained from a command execution expression (6.6) is converted to a value and returned to expression evaluation according to the rules of 8.7, while simultaneously being relayed to stderr in real time as the command execution log (12.3).

### 9.2 Ingestion of Standard Input

Ingestion of standard input targets `run` / `eval` and is performed before function evaluation begins by the following procedure, when the function called can refer to `stdin`: when it, or a declaration it reaches, or the environment of one of the program's command declarations, names `stdin` (9.3). A function that cannot refer to it cannot observe its contents, so stdin is then not read at all, and the run does not wait for it to close. Because `repl` uses stdin as an interactive input channel, it does not perform the ingestion of this section, nor does it bind the `stdin` reference variable at the prompt (9.3, 11.9).

1. Read stdin until EOF.
2. Fix the entire input that was read as a single input snapshot.
3. Decode the input snapshot to a UTF-8 string by the rules of 9.4 and produce a `String` value.
4. Bind the conversion result to the reference variable of 9.3 before starting function evaluation.

Rules:

- Behavior in which additional stdin is received during execution and reflected into evaluation is outside the scope of this specification.
- Empty stdin is also treated as a success case and is converted to the empty string `""`.
- If an I/O failure occurs before EOF is obtained, it is a runtime error.

### 9.3 Standard Input Reference Variable

The runtime must provide a read-only reference variable `stdin` for accessing the decoded standard input.

Rules:

- `stdin` is treated as a reserved identifier and must not be rebound by user definitions.
- The binding of `stdin` is established exactly once per execution unit.
- The visibility of `stdin` takes effect from the top-level environment at the start of evaluation, and it is referenceable according to the ordinary name resolution rules (7.2).
- `stdin` is treated as an immutable value; destructive updates are not permitted.
- `stdin` cannot be used at the `repl` prompt. Because no binding is provided there, a reference in a declaration or an expression typed at the prompt is an undefined reference error (`E-NAME-UNDEFINED`). A reference in the target module, or in a module it imports, does not stop the session from loading it; evaluated in the session, it reads the empty string (11.9).

Type rules:

- The static type of `stdin` is fixed to `String`. It must not be changed by implementation or CLI settings.
- Structuring such as line splitting or JSON interpretation is performed within the language by applying functions of the built-in library (e.g., `split(stdin, "\n")` (15.3), `from_json(stdin)` (15.8)). The transition from the result of `from_json` (`Any`) to a concrete type uses `cast` (15.8) in combination, or `case` type dispatch (6.4) where the input may take more than one shape.

### 9.4 Standard Input Decoding

Standard input is always decoded as a UTF-8 string and bound to `stdin` as a `String` value.

Rules:

- The input snapshot must be decoded as UTF-8.
- No CLI options are provided for selecting input structuring (line splitting, JSON interpretation, etc.). This is because if the decoding method depended on settings outside the language, the type of `stdin` and the meaning of the program would change per invocation. Structuring is performed explicitly within the language as in 9.3.

Failure rules:

- Input that cannot be decoded as UTF-8 is a runtime error.
- Decoding errors must be mapped to the external I/O error classification of Chapter 14 (`E-IO-DATA-DECODE`).

### 9.5 Role of Standard Output

Standard output is the main channel for passing evaluation results to the outside.

Rules:

- When `eval` completes function execution, the evaluation result is output to stdout in the specified encoding scheme (11.3).
- `run` does not output the evaluation result to stdout. The main purpose of `run` is task execution, and observation of results is done via execution logs and execution events (Chapter 12).
- If the evaluation result of `eval` is `Void`, the stdout output may be empty.
- Nothing other than the return value must be output to stdout. Diagnostics, logs, and relays of child process output are all output to stderr (9.6, 12.3).
- Details of the output encoding scheme follow 11.3 and Chapter 13.

### 9.6 Role of Standard Error

Standard error is the dedicated channel for execution failures, warnings, and diagnostics.

Rules:

- stderr is the destination for all logs. At least the following must be output to stderr.
  - Command execution logs (real-time relay of the child process's standard output and standard error; 12.3)
  - Execution logs (12.2), including the lines emitted by the built-in `log` (15.12)
  - Error diagnostics for syntax, static verification, and runtime failures (Chapter 14)
- The contents of stderr may include machine-readable error codes (Chapter 14) in addition to human-readable messages.
- The presence or absence of output to stderr must not affect the meaning of stdout (the main result).
- A command's standard error output is, in parallel with the relay to stderr (12.3), captured into the `stderr` of `CommandResult` (8.7) and into the `message` of the failure values of `$`, `$1`, and `$2` (6.6).

### 9.7 Inter-Function Data Flow and Pipes

Data flow in Lask is expressed by function application, return values, and the pipe operator (6.2).

Data passing rules:

- Value passing between functions is performed only through positional arguments, keyword arguments, and return values.
- `e |> f` is sugar for `f(e)`, passing the left-hand result to the right-hand function.
- `f >> g` denotes function composition and is treated at evaluation time as a single data flow that passes the result of `f` to `g`.
- `map(xs, body)` aggregates element-wise data flow into an array. When the result is not needed and the purpose is side effects, use `for_each(xs, body)`.

Rules for connecting to I/O:

- The only entry point from external input into internal expressions is the `stdin` binding.
- The exits from internal expressions to external output are the stdout output of the evaluation result in `eval` (9.5) and the stderr output for failures and diagnostics.
- Command execution expressions reconnect external process output to the expression data flow as `String` values.

Example:

```lask
normalize() = do {
  text = stdin
  text
  |> trim
  |> to_lower
}

fanout(xs: Array<String>) =
  map(xs, \(x) -> concat("item:", x))
```

### 9.8 Secret References

A secret reference is a process environment variable whose value names a secret held in an external store rather than holding it. It is resolved when a program reads the variable (15.9), so that a program reads a credential the same way whether the environment holds the credential itself or says where to fetch it. What changes between one environment and another is the environment, never the program:

```bash
# production
export LASK_SECRETS="vault"
export VAULT_ADDR="https://vault.example.com"
export VAULT_ROLE_ID="..." VAULT_SECRET_ID="..."
export AWS_ACCESS_KEY_ID="{vault://aws/creds/deploy#access_key}"
export AWS_SECRET_ACCESS_KEY="{vault://aws/creds/deploy#secret_key}"

# development
export AWS_ACCESS_KEY_ID="AKIA..."
export AWS_SECRET_ACCESS_KEY="..."
```

```lask
aws(key_id: String, secret: String) =
  #amazon/aws-cli:2.31.9{ env: { "AWS_ACCESS_KEY_ID": key_id, "AWS_SECRET_ACCESS_KEY": secret } }

deploy(
  --key_id!!: String = get_env("AWS_ACCESS_KEY_ID"),
  --secret!!: String = get_env("AWS_SECRET_ACCESS_KEY")
): String = $[aws(key_id, secret)] aws sts get-caller-identity
```

Form:

```ebnf
SecretReference = "{" Scheme "://" Body "}" .
Scheme          = lower_letter { lower_letter | decimal_digit | "+" | "." | "-" } .
lower_letter    = "a" … "z" .
Body            = ref_char { ref_char } .
```

- The grammar is that of a variable's value, not of Lask source. `ref_char` is any character, and a reference ends at the value's last `}`, so that `Body` may hold a `}` of its own. What `Body` means is the scheme's.
- A variable is a reference only when its **whole** value has this form. A reference embedded in a longer value (`"x-{vault://...}"`) is not recognized, and the value is read as it is.
- A value that starts with `{`, a scheme and `://` but does not end the reference with its closing `}` is a malformed reference (`E-IO-SECRET-REF`), never an ordinary value: a mistyped reference must not be handed on as a password.
- The scheme selects the store. The schemes an implementation provides are listed below; any other is `E-IO-SECRET-PROVIDER`.

Enabling stores:

- The process environment variable `LASK_SECRETS` lists the schemes a run may resolve, separated by commas or white space (`LASK_SECRETS=vault`). A reference whose scheme is not listed is `E-IO-SECRET-PROVIDER`, whatever else is configured.
- The list is read from the environment, not from the program, so that which stores a program may reach is decided by whoever runs it.

Reading:

- `get_env`, `find_env` and `get_env_or` (15.9) resolve a reference and return the value it names. A reference that cannot be resolved is an external I/O error (14.6) whose message names the variable and the reference and never a value or a credential. In particular `find_env` does not return `Null` for it: the variable is set, and what it names must exist.
- `has_env` does not resolve a reference, and makes no request: a variable holding one is set.
- A value resolved from a reference is registered for masking (12.8). This is the one case in which a value is registered because of where it came from: writing a reference is how the environment declares the value secret. Binding it to a `!!`-marked name (6.10) remains good practice and changes nothing.
- A run reads each secret at most once. Two references that name the same secret (the same path and version, differing in their field at most) are answered by the same read, also when they are read concurrently (6.3). For a store that issues a new credential on every read, this is what makes the fields of one credential agree.
- A resolved value is kept in memory for the rest of the run only. Nothing is written to disk.
- Resolution never changes the process environment. A command reads the variables of its execution environment (10.6), and a `local` command that reads the variable itself sees the reference, not the secret; a value reaches a command only as the program passes it on, for instance as `#alpine:3.20{ env: { "TOKEN": get_env("TOKEN") } }`.
- Nothing that does not evaluate a program resolves a reference: `check`, `lsp serve`, completion and help never reach a store. `cmd --help` (11.8) reports a command whose environment reads a reference without resolving it.

The `vault` scheme (HashiCorp Vault, and stores serving the same HTTP API, such as OpenBao):

```ebnf
VaultBody = Path [ "?version=" Version ] "#" Field .
Path      = Name { "/" Name } .
Version   = decimal_digit { decimal_digit } .
Field     = ref_char { ref_char } .
```

- A `Name` is one or more characters other than `/`, `?` and `#`, and is neither `.` nor `..`. The path ends at the first `?` or `#`, and the field is everything after the first `#`. `Version` is a positive integer, and `version` is the only parameter a reference takes. A body outside this form is `E-IO-SECRET-REF`.

- The path is written as `vault kv get` takes it, and the field names one key of the secret: `{vault://secret/app#password}`. The field is required.
- Whether the path is on a key/value version 2 mount is asked of the server. There the path is read at its `data/` location and `version` selects a version, the latest when omitted. On any other mount the path is read as written, and a `version` is `E-IO-SECRET-REF`. When the server will not say, the path is read as written.
- Configuration comes from Vault's own variables, so that an environment prepared for the Vault CLI serves unchanged: `VAULT_ADDR` (required), `VAULT_NAMESPACE`, and `VAULT_CACERT`, which trusts the certificate authority in that file instead of the system's.
- Credentials are, in order of precedence: `VAULT_TOKEN`; AppRole login with `VAULT_ROLE_ID` and `VAULT_SECRET_ID`; the token `vault login` leaves in `~/.vault-token`. None of them is `E-IO-SECRET-PROVIDER`. A run logs in at most once.
- A response is awaited for at most ten seconds.
- A request carries the token, so it follows at most one redirect: the `307` or `308` with which a standby node names the active one, as the Vault CLI follows it. Any other redirect, a second one, or one from `https` to `http` is not followed and is `E-IO-SECRET-UNREACHABLE`.

The `aws-sm` and `aws-ssm` schemes (AWS Secrets Manager and AWS Systems Manager Parameter Store):

```ebnf
AwsSmBody  = SecretId [ "?version-stage=" Param | "?version-id=" Param ] [ "#" Field ] .
AwsSsmBody = Name [ "?version=" Version | "?label=" Param ] [ "#" Field ] .
SecretId   = id_char { id_char } .
Name       = id_char { id_char } .
Param      = param_char { param_char } .
```

- `id_char` is any character other than `?` and `#`, and `param_char` any other than `&` and `#`. A body takes at most one parameter. A body outside this form is `E-IO-SECRET-REF`.
- A `SecretId` is a secret's name or ARN, and a `Name` a parameter's name as `aws ssm get-parameter` takes it: `{aws-sm://prod/db#password}`, `{aws-ssm:///prod/db/password}`. A secret named by ARN is read in the ARN's region.
- `version-stage` or `version-id` selects a version of a secret, `AWSCURRENT` when neither is given; `version` or `label` selects a version of a parameter, the latest when neither is given. A parameter is read decrypted.
- Without a field, the reference names the whole value. With one, the value must be a JSON object, and the field names one of its keys; a key whose value is not a string is given as JSON, and a `null` one is absent. A binary secret is given as its base64 encoding, as the API gives it, and has no fields.
- Requests are made over HTTPS to the regional endpoint and signed with Signature Version 4. `AWS_ENDPOINT_URL_SECRETS_MANAGER`, `AWS_ENDPOINT_URL_SSM`, `AWS_ENDPOINT_URL_STS` and `AWS_ENDPOINT_URL` name other endpoints, as they do for the AWS SDKs.
- Configuration comes from AWS's own variables and shared files, so that an environment prepared for the AWS CLI serves unchanged. The region is `AWS_REGION`, `AWS_DEFAULT_REGION` or the profile's `region`; there is no default. The profile is `AWS_PROFILE`, else `default`, read from `AWS_CONFIG_FILE` and `AWS_SHARED_CREDENTIALS_FILE` (`~/.aws/config`, `~/.aws/credentials`).
- Credentials are taken from the first of these that is configured, the order of the AWS SDKs: `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY` (with `AWS_SESSION_TOKEN`); `AWS_WEB_IDENTITY_TOKEN_FILE` and `AWS_ROLE_ARN`, exchanged at STS; the profile's keys, or its `credential_process`, which is run; for a profile that signs in otherwise (SSO, an assumed role), `aws configure export-credentials`, which requires the AWS CLI; the container credentials endpoint (`AWS_CONTAINER_CREDENTIALS_RELATIVE_URI` or `_FULL_URI`); the instance metadata service, unless `AWS_EC2_METADATA_DISABLED` is `true`. Half of a pair, a profile that is named and absent, or no source at all is `E-IO-SECRET-PROVIDER`; a source that yields no credentials is `E-IO-SECRET-AUTH`.
- A run obtains credentials once per scheme and asks STS `GetCallerIdentity` who they belong to, which any credentials may ask; credentials STS rejects are `E-IO-SECRET-AUTH`.
- A response is awaited for at most ten seconds, from the instance metadata service and the container endpoint two; a command (`credential_process`, the AWS CLI) for at most sixty.

The `op` scheme (1Password):

```ebnf
OpBody = Vault "/" Item "/" [ Section "/" ] Field [ "?" Query ] .
```

- The body is 1Password's own secret reference, read as the 1Password CLI reads it: `{op://Private/GitHub/token}` is the value of `op read op://Private/GitHub/token`. `Vault`, `Item`, `Section` and `Field` are non-empty and hold no `/`; what else they may hold, and the `Query` (such as `?attribute=otp`), are 1Password's. A body without three or four parts is `E-IO-SECRET-REF`.
- The store is reached through the 1Password CLI, `op`, which must be on `PATH`; it is given the run's process environment and signs in as it would on its own: with `OP_SERVICE_ACCOUNT_TOKEN`, through a Connect server with `OP_CONNECT_HOST` and `OP_CONNECT_TOKEN` (half of that pair is `E-IO-SECRET-PROVIDER`), or through the 1Password app.
- Each reference is one read and names the whole value; there are no fields beyond 1Password's own.
- What `op` reports when it fails decides the code: a vault, item or field that does not exist is `E-IO-SECRET-NOT-FOUND`, a session that is not signed in or a token that is refused `E-IO-SECRET-AUTH`, and anything else `E-IO-SECRET-UNREACHABLE`.
- A command is awaited for at most sixty seconds, which leaves time to approve a request in the 1Password app.

The `keychain` scheme (the current user's keychain: on macOS the Keychain, elsewhere the Secret Service, as GNOME Keyring and KWallet serve it):

```ebnf
KeychainBody = Service [ "?account=" Account ] .
```

- `Service` is one or more characters other than `?`, and `Account` one or more other than `&`. A body outside this form is `E-IO-SECRET-REF`.
- The reference names a generic password by its service and, when given, its account. On macOS it is read with `security find-generic-password -s Service [-a Account] -w`; elsewhere with `secret-tool lookup service Service [account Account]`, which reads the item stored with those attributes (`secret-tool store --label=... service Service account Account`). The tool must be on `PATH`.
- An item holds one value, which the reference names whole; there are no fields.
- No item is `E-IO-SECRET-NOT-FOUND`. On macOS a keychain that refuses (locked, or access denied) is `E-IO-SECRET-AUTH`; a Secret Service that cannot be reached is `E-IO-SECRET-UNREACHABLE`.
- A command is awaited for at most sixty seconds, which leaves time to unlock the keychain or allow the access.

Every scheme:

- A store reached through a command-line tool runs it with standard input closed and its output captured: nothing it prints reaches the terminal, and a value is never shown.
- A reference without a field names the whole value; a field asked of a value that is not a JSON object, or that the object does not have, is `E-IO-SECRET-NOT-FOUND`.

Errors (14.6), all catchable and exiting with code `3` when uncaught (14.8):

| Code | Condition |
| --- | --- |
| `E-IO-SECRET-PROVIDER` | The scheme is unknown or not enabled in `LASK_SECRETS`, or the store is not configured (for a store reached through a tool: the tool is not on `PATH`). |
| `E-IO-SECRET-REF` | The reference is malformed. |
| `E-IO-SECRET-UNREACHABLE` | The store cannot be reached or does not answer, or cannot serve reads (for Vault: sealed or uninitialized), or its tool does not finish. |
| `E-IO-SECRET-AUTH` | No credentials are obtained, login fails, or the credentials do not allow reading the path. |
| `E-IO-SECRET-NOT-FOUND` | The path, the version or the field does not exist. |

## 10. Execution Environments

This chapter defines the execution environments that can be specified when invoking commands, and their responsibilities.

### 10.1 The `Environment` Type and Environment Expressions

`Environment` is a built-in primitive type (4.1) representing an execution target: where a command runs, and in which image. `Runnable` (4.1) is an environment together with the run options it is run with (10.2), and is what `run` (6.6) receives as its first positional argument. `Environment` values are constructed only by evaluating an environment expression (6.7), and `Runnable` values only by `runnable` (15.5) and its sugar `#head{...}` (6.7), and as the session `with_container` gives its body (15.5). An `Environment` conforms to `Runnable` (4.4): it is a runnable with no run options.

Rules:

- `Environment` and `Runnable` are names of `BaseType`, and no type alias can take them (4.2).
- `Environment` values must be resolvable to at least the following 2 profiles.
  - `local`: `#local` (local execution)
  - `container`: a registry-reference head `#<image>` or a recipe head `#./<Dockerfile>` (container execution)
- The `env` argument of `run` must be normalized to an `Environment` or `Runnable` value at evaluation time.
- There is no default execution environment. Every command execution expression determines its environment from the expression itself — from its environment specification, or by dispatch over its command string (6.6, 10.9) — and an expression that determines none is a static error (`E-TYPE-COMMAND-NOENV`). Local execution is written `#local`, like any other environment, or is registered for a program by a command declaration (Chapter 5).
- No CLI option or other external configuration may supply or replace the environment of a command, or name its image. A value from outside the program may reach a run option, as an argument passed to a function that gives it to `runnable` (15.5); it cannot reach the image.
- The rule replaces an earlier implicit fallback to `#local`. Its purpose is that a program's dependence on the host be stated rather than assumed: under a fallback, deleting a command declaration or mistyping a program name left the command running against whatever the host happened to provide, which is the failure Lask exists to prevent.

Type conformance:

- The type and signature of `run` follow the definition in 7.5.
- Passing a value other than `Environment` or `Runnable` to the `env` argument is a type error.

### 10.2 Target Environment Profiles and Their Options

The execution environment profiles specified by this specification are `local` and `container`. Both are self-contained on the host running Lask. Environments that span hosts are not provided: their contents cannot be pinned, they carry state between runs, and no boundary can be placed around what they may do. A remote host is reached by running a client for it inside a container (`$[#alpine:3.20] ssh ...`), which keeps the tool that reaches it pinned.

The host running Lask is a POSIX system, such as Linux or macOS. Windows is not a host: on Windows, Lask runs inside WSL 2, where the host is the Linux distribution it runs in.

- Both profiles therefore run a command string with a POSIX shell, `/bin/sh`, so a command string has one meaning, its escaping one form, and its syntax one check (6.6), whichever environment it runs in.
- The container engines a Windows machine runs Linux containers with already run them in a WSL 2 virtual machine, so a project that uses containers on Windows already depends on it.

- `local`: local process execution on the calling host
  - Written `#local`. It takes no options.
- `container`: execution inside a container, run by the container engine of 10.10, whichever it is
  - The image is named by the head of the environment expression (6.7), in one of two forms.
    - **Registry reference**: `#<reference>`, an image in a registry. It may carry a registry, a tag or a digest, or none of them: a bare repository name names its `latest`. Whatever a reference names upstream, the lock pins the image it resolved to when it was materialized (10.3), so a reference that moves upstream does not move a run.
    - **Recipe**: `#./<path>`, a Dockerfile, with the image options `context`, naming its build context, `inputs`, naming the files of it the build is given, and `build_args`, supplying the build arguments the recipe hash covers (10.3). `context` defaults to the directory containing the Dockerfile. `context`, `inputs` and `build_args` given to a registry reference are static errors (`E-TYPE-ENV-CONSTRUCT`), because there is then no build for them to reach.
  - Image options: `platform` (`String`) for either form, and `context` (`String`), `inputs` (`Array<String>`), `build_args` (`Map<String, String>`) and `build_network` (`"none"` or `"default"`, 10.3) for a recipe. They decide which image is materialized and run: `platform` selects a variant of a multi-platform image, or the platform a recipe is built for. They are given only in a head's own argument list, as literals containing no interpolation (6.7), so that the set of images a program uses is determinable by reading its source (10.3).
  - `inputs` lists the files and directories a build is given, as paths relative to `context` that do not leave it (`E-TYPE-ENV-CONSTRUCT`). The build sees them, at those paths, and nothing else of the context: a `COPY` of a file that is not among them fails, and a recipe without `inputs` builds from its Dockerfile alone.
    - A directory stands for every file under it, except what is in a directory named `.git`; `"."` is the whole context. An empty directory is not given.
    - A symbolic link is given as a link, never followed. A path that reaches an input through a link leading out of the context is refused.
    - Of a file's mode, only whether its owner may execute it is kept.
    - A `.dockerignore` has no effect unless it is an input itself.
  - The Dockerfile and `context` are relative to the directory of the module in which the expression is written, and must resolve inside the tree of that module. A path escaping that tree is a static error (`E-TYPE-ENV-CONSTRUCT`). A recipe is therefore covered by the module's content hash (Chapter 5) and cannot be altered without invalidating the pin.
  - Both keep naming the same file wherever the environment is later used: from a module that imports it, or from a project that depends on the tree. A library can therefore ship the recipes of its environments beside them.
  - Run options configure the container. They are given to `runnable` (15.5), or in braces after a head (6.7), and make a `Runnable`. Implementations may provide further run options (e.g. `memory`, `cpus`); an unknown option name must be a static error (7.7).
  - A run option takes any expression of its type, like an argument anywhere else. It is resolved when a command runs.
  - The order options are written in is not part of the value. Two runnables with the same image and the same options set are structurally equal (8.8), so dispatch does not see them as two environments (10.9).
  - A run option must not be able to unsettle what this chapter fixes elsewhere: the image, the process launch method, the mount of the base directory beyond moving it and narrowing what it permits (10.5), the streams (9.1, 11.8), or the rule that images are materialized only by `sync` (10.3). An option that would override one of those is outside what may be provided.
  - Notation examples: `#alpine:3.12`, `#./infra/Dockerfile(context = ".")`, `#./Dockerfile(inputs = ["package.json", "package-lock.json"])`, `#node:24.21.0-alpine3.24(platform = "linux/amd64")`; with run options, `#alpine:3.12{ memory: "4g" }`, `runnable(e, memory = "4g")`

The run options this implementation provides:

| Group | Options |
| --- | --- |
| Resource limits | `memory`, `memory_swap`, `memory_reservation`, `cpus`, `cpu_shares`, `cpuset_cpus`, `cpuset_mems`, `pids_limit`, `shm_size`, `blkio_weight`, `ulimits` |
| Execution context | `workdir`, `user`, `env`, `hostname`, `init` |
| Confinement | `read_only`, `tmpfs`, `cap_drop` |
| Network | `network`, `egress`, `dns`, `dns_search`, `add_hosts`, `publish` |
| Host filesystem | `base_mount`, `base_access`, `volumes` |

- `ulimits`, `tmpfs`, `cap_drop`, `dns`, `dns_search`, `publish` and `volumes` are `Array<String | Null>`, and `egress` is `Array<String | Null> | Null`, since an empty `egress` is not one left out (10.12); `env` and `add_hosts` are `Map<String, String | Null>`; `init` and `read_only` are `Bool | Null`; `cpus`, `cpu_shares`, `pids_limit` and `blkio_weight` are `Number | Null`; `base_access` is `String | Map<String> | Null`; the rest are `String | Null`.
- A value already typed `Array<String>` or `Map<String, String>`, or for `egress` `Array<String> | Null`, conforms to these types (4.4); it holds no null to leave out.
- An option given `null` is left out, as if it had not been written; so is a `null` element of a list or a `null` value of a table, and an empty list or table gives nothing, except for `egress`, which lists what a container may reach rather than what it is given, so that an empty list admits no destination (10.12). This is how an argument says "not given" — a function that builds a runnable passes its own optional parameters straight through. Any other value is passed as given, the empty string included: `env = {"PAGER": ""}` sets the variable to the empty string.
- `workdir` is the explicit working directory 10.5 gives precedence over the default.
- `env` sets variables of the container over those its image and engine give, and over the proxy's of `egress` (10.6).
- A value of `env` must not appear on the command line of a process lask starts, which every user of the host can read: `env` is where a program passes a credential to a container (9.8). This implementation names each variable on the engine client's command line (10.10) and sets its value in the client's environment, from which the client takes it. A variable the client reads itself cannot be set for it that way, since that would change which engine it reaches or how; it is written instead, with its value, to a file the client is given with `--env-file`, in a directory of its own that only the user can enter, and removed once the client has exited (for a `with_container` session, once its container has started). Since the file holds a variable to a line, such a variable whose name is empty or holds `=` or a line break, or whose value holds a line break, is refused when the command is launched (`E-IO-ENV-RESOLVE`) rather than put on a command line. A variable the client reads itself is, in any case, a name ending with `_PROXY`, or `PATH`, `HOME` or `SSH_AUTH_SOCK`, and, by engine:
  - `docker`: a name beginning with `DOCKER_`.
  - `podman`: a name beginning with `CONTAINER_`, `CONTAINERS_`, `PODMAN_`, `BUILDAH_` or `XDG_`, or `TMPDIR` or `REGISTRY_AUTH_FILE`.
  - `nerdctl`: a name beginning with `CONTAINERD_`, `NERDCTL_`, `BUILDKIT_`, `CNI_` or `XDG_`, or `TMPDIR`.
- `base_mount` is the path in the container the base directory is mounted at, `/work` when it is not given. It is an absolute POSIX path, normalized (no empty, `.` or `..` component, no trailing `/`); it is not `/`, and not `/proc`, `/sys` or `/dev` or a path under them, which the engine itself provides. The default working directory follows it (10.5).
- `base_access` is what the mount of the base directory permits, `"rw"` when it is not given:
  - `"rw"`: the base directory is mounted read-write, as when the option is not given.
  - `"ro"`: it is mounted read-only.
  - `"none"`: it is not mounted. `base_mount` given with it is `E-TYPE-ENV-CONSTRUCT`, since there is then nothing to mount; the default working directory is still `/work`, an empty directory.
  - A table maps paths to those three modes. A key is a path relative to the base directory, normalized as for `base_mount` and written without a leading `./`, or `"."` for the base directory itself; `"."` must be present, so that what a path no key names is given is written out rather than guessed. A path takes the mode of the longest key that is it or one of its ancestors, so `{".": "ro", "dist": "rw"}` mounts the base directory read-only with `dist` writable in it. A path whose mode is `"none"` is hidden: a directory appears empty, and a file appears empty.
  - A key that is `..` or begins with it, an absolute path, or one containing a comma (which `--mount` would split, below), is `E-TYPE-ENV-CONSTRUCT`, as is a mode other than the three. Both are found statically when the value is written as a literal, and are `E-RUNTIME-VALUE` when the command runs otherwise.
  - When a command runs, a path given `"rw"` or `"ro"` must exist on the host and must resolve, symbolic links followed, inside the base directory; otherwise the command does not run (`E-IO-ENV-RESOLVE`), so no mount reaches past the base directory. A path given `"none"` that does not exist has nothing to hide, and is passed over.
- This implementation mounts each key of `base_access` with the client's `--mount`, from the shortest path to the longest, so that the longer is mounted over the shorter: a path given `"rw"` or `"ro"` as a bind mount of the host path, a directory given `"none"` as an empty `tmpfs`, and a file given `"none"` as a bind mount of an empty read-only file. `--mount` splits its fields on commas, so a `base_mount` containing a comma is `E-TYPE-ENV-CONSTRUCT`.
- `volumes` mounts host paths and named volumes, each entry read as 10.11 reads it (Access sets). Lask gives the engine client the path it checked rather than the one written: a host path normalized, and a source beginning with `.` resolved against the base directory into an absolute path, rather than left for the client to resolve against the directory it is started in.
  - When a command runs, a host path is resolved, symbolic links followed, as far as it exists. The command does not run (`E-IO-ENV-RESOLVE`) when a source beginning with `.` resolves outside the base directory, as a key of `base_access` must not; or when the path resolves to one that gives a container what the host has (10.11, Access sets) and the path as written, normalized, does not, so that no link carries a mount past the check.
  - Besides the paths 10.11 lists, a path gives what the host has here when it is, or is a directory that holds, the directory the variable `XDG_RUNTIME_DIR` of lask's process names, where a rootless engine keeps its socket, or the socket a `unix://` value of `DOCKER_HOST` or `CONTAINER_HOST` names. These are known only when a command runs, and the check of 10.11 reads no variable of the process.
- `egress` admits only the destinations it lists, through a proxy Lask provides (10.12). It is not given with `network` or `publish`.
- `read_only`, `tmpfs` and `cap_drop` narrow the permission boundary of 10.7, and so do `base_access`, `egress` and `network = "none"`; `publish` and `volumes` widen it, and a module that uses them says so where the environment is written. What they permit, and what an access constraint permits, is compared as 10.11 describes.
- A `Bool` parameter left `false` is the daemon's own default and is not passed; nothing is inferred from its absence.
- `init` is the exception: it is on unless set to `false`. The container runs an init process as PID 1, which passes the termination request of 8.7 on to the program; a program that is PID 1 itself has no default signal handlers and would ignore it until the grace period ran out. `init = false` runs the program as PID 1.

Each profile has at least the following execution attributes.

- Process launch method
- Working directory resolution rules
- Environment variable injection rules
- Permission boundary and access constraints

How this implementation launches a command:

- `container`: the container is started with the image's entrypoint replaced by `/bin/sh`, and the command string is run by it as `/bin/sh -c <command string>` would run it. This implementation gives the command string to `/bin/sh` on its standard input, which the shell reads to the end, with its builtins alone, before running the command with that input empty, as a command's is: so the command string is on no command line, neither the engine client's on the host nor the shell's in the container, both of which the host's process list shows. An image must therefore provide `/bin/sh`; an image without a shell (a distroless or `scratch`-based tool image) cannot run a command, and is wrapped in an image that has one.
- `local`: the command string is run by the host's shell, as `/bin/sh -c <command string>`.

Implementations may extend with additional profiles, but must not break compatible behavior with the above 2 profiles.

### 10.3 Container Image Resolution and Materialization

A `container` environment names its image by its head, as a registry reference or as a recipe (10.2). Both forms are resolved to a concrete, immutable image ahead of execution and recorded in the lock file (Chapter 5).

Statically known images:

- An image is named only by a head (6.7), and its image options are literals. The images a program can use are therefore found by reading its source files, without evaluating them, and every one of them can be materialized and pinned ahead of execution.
- The images a program requires are those named by the heads reachable from its entry module (11.4): from its declarations, keyword parameter defaults included, from the declarations it re-exports, by name or through a namespace, which the command line calls as it calls the module's own (11.2), and from the environments of its command words, through every declaration they reference, in any module. A head in a module of the graph that nothing reachable references is not required.
- Reachability over-approximates, as 11.4 does. A function's default image counts whenever the function is reachable, even where every caller passes another.
- A program also requires the egress proxy image (10.12) when a reachable runnable is given `egress`, other than as a literal `null`.

Materialization:

- A registry reference is pulled and resolved to a digest. The digest is recorded in the lock and verified on subsequent pulls; a mismatch is `E-IO-IMAGE-DIGEST`.
- A reference the lock already pins is pulled by its digest, not by what is written: a machine that has never seen the image gets the very image the lock names, whatever the tag names upstream today. A reference the lock does not pin is pulled as written, and the digest it resolves to is recorded; it is then pulled once more by that digest, so that the daemon holds the pinned image under a name of its own, independent of the tag.
- A reference written with a digest (`#alpine@sha256:...`) pins itself: it is recorded with that digest.
- A reference with `platform` is pulled for that platform. The digest the lock records is the one the reference resolves to, which for a multi-platform image is that of its index and covers every platform; the same reference used with several platforms is one lock entry, materialized once per platform.
- The pin moves only when the program does. Writing another reference — a new tag — materializes a new image; the same tag pointing somewhere new upstream changes nothing until its entry is removed from the lock.
- A recipe is built, for its `platform` if one is given. Two hashes, each the 64 lower-case hexadecimal digits of a SHA-256, tell it apart:
  - The recipe hash covers the recipe as declared: the contents of the Dockerfile, the path of the build context, the paths of the `inputs`, the declared build arguments, the platform, and a build with no network (below). The lock records it, as `lask/<recipe hash>`.
  - The image is tagged `lask/<image hash>`, the image hash covering the recipe hash and the contents of the `inputs`: the path of each file, whether it is executable, and its bytes. What is hashed is what the build is given (10.2).
  - A changed recipe or a changed input therefore yields a different image and cannot reuse a cached one, in the same project or in another. An input that changes does not make the lock stale, since the project's own version control pins it: `run` then reports the image missing (`E-IO-IMAGE-MISSING`) until `sync` builds it, and `sync --frozen` builds it.
  - The recipe hash names no dependency: a recipe in a dependency has a context path under `.lask/deps` that holds the dependency's content hash (Chapter 5), so two dependencies share an image only when their recipes are the same content.
- Builds are performed with no host mount, with a context that holds the declared inputs only (10.2), without privileged mode, and without host networking.
- What a build's steps reach is the network the engine gives a build, unless the recipe is given `build_network = "none"`, which builds it with no network at all. A recipe a dependency writes builds as it is written, so what a project's builds may reach is read in its recipes, and `sync`'s summary and `envs list` show a recipe built with no network as `(no network)`. A build cannot be given `egress` (10.12): an engine places a build's steps on no network Lask makes, so it is reached either without a network or with the engine's own.
- A recipe built with no network is an image of its own: its hash covers that too, so an image a build with the network made is never taken for one, and its lock entry is keyed `#<Dockerfile>(build_network = "none")`. A recipe built with the default network hashes as it did before `build_network` was covered, whether it gives `"default"` or nothing.

Timing:

- `check`, `run`, `eval`, `envs`, and `cmd` must not build or pull an image. A build instruction is arbitrary code execution, and making it reachable from an implicit path would reintroduce the load-time execution that Chapter 5 otherwise excludes. An implementation must keep the container runtime from pulling on their behalf, including for a platform the image on the daemon was not materialized for.
- `repl` is the exception for pulls. It evaluates what is typed at it, which no one else runs and no lock records, so a reference the lock pins runs as pinned and any other runs as written, the daemon pulling it if it must. It builds nothing.
- Images are materialized only by `lask sync` (11.7).
- If a required image is absent when a command is to be executed, it is an external I/O error (`E-IO-IMAGE-MISSING`). The diagnostic must name the command that materializes it.

### 10.4 Environment Resolution Rules

Environment resolution is performed immediately before command launch by `run`.

Resolution procedure:

1. Evaluate the `env` expression to obtain an `Environment` value (profile, image and options).
2. Classify the value's profile as one of `local` / `container`.
3. For `container`, resolve its image to the image recorded in the lock file (10.3).
4. Normalize into an executable concrete runtime configuration.

Resolution rules:

- A `container` value is resolved to the digest or the content-addressed local tag recorded for it in the lock file (10.3), and runs as that image: a registry reference as its repository at the pinned digest. If the lock has no entry, or the image is absent from the target daemon, it is `E-IO-IMAGE-MISSING`, and the diagnostic names `lask sync`. An image is told absent only by a daemon that answers: when the daemon cannot be reached, it is `E-IO-ENV-RESOLVE`, which `lask sync` would not mend.
- A reference written with a digest resolves to itself, entry or not.
- Every image a `container` value can carry was written as a head (6.7), so a missing entry means only that the lock is behind the program; there is no image the lock cannot record.

Failure rules:

- Invalid heads and options are static errors (`E-TYPE-ENV-CONSTRUCT`) and do not occur in the runtime resolution of this section. The only means of specifying an execution environment is the in-language environment expression (no means of supplying an execution environment from the CLI is provided; 11.1).
- Absence of the execution infrastructure (container engine unreachable, image not materialized, etc.) is a pre-execution error.
- Resolution failure must be classified as an external I/O or runtime error in Chapter 14.

Determinism:

- The same environment value and the same lock file resolve to the same image: the digest a registry reference is pinned to, or the tag of a recipe (10.3). Resolution reads nothing else.

### 10.5 Working Directory Rules

The working directory (cwd) is the base for relative path resolution during command execution.

Rules:

- The default cwd for `local` is the project base directory where execution started.
- The default cwd for `container` is the working directory determined by the implementation inside the container.
  - This implementation bind-mounts the project base directory in the container, read-write at `/work` unless the run options `base_mount` and `base_access` (10.2) move it or narrow what it permits, and uses the path it is mounted at as the default cwd. A relative path in a command therefore names the same file on the host and in the container wherever the base directory is mounted, and a file the command writes there is on the host afterwards, where the mount permits writing.
- An explicit specification takes precedence over the default cwd.
- If the cwd does not exist or is inaccessible, it is a pre-execution error.

Portability requirements:

- Implementations must absorb differences in path separators and absolute/relative resolution so that the intent of the same script is preserved.

### 10.6 Environment Variable Rules

The variables a command is started with depend on its environment, and on nothing outside the program: no CLI option or setting supplies or replaces them (10.1).

- `local`: the command inherits the process environment of lask as it is. A variable that holds a secret reference is seen as the reference, not as the secret (9.8). `#local` takes no run options (10.2), so nothing is added or removed.
- `container`: the command sees the variables the image and the engine give a container, with the variables of the run option `env` (10.2) set over them. A container given `egress` is also given the variables of the proxy, unless `env` sets them (10.12), and a command run in a `with_container` session carries the marker variable of 15.5. No variable of lask's own process reaches a container unless `env` passes it, as `{"TOKEN": get_env("TOKEN")}` does.
- Where two of these set the same variable, `env` wins over the variables of the proxy, and both win over the image and the engine. The marker of a session is set by lask on each command it runs there, and `env` does not replace it.

### 10.7 Permission Boundary

Each profile must explicitly have the following permission boundaries.

- Filesystem access boundary
- Network access boundary
- Executable command boundary

Rules:

- `local` is bounded above by the calling process's privileges.
- `container` is bounded above by the privileges within the container isolation boundary.
- The filesystem functions (15.11) are bounded by the same boundary as command execution in the environment they are given: they see exactly the filesystem that environment's commands see, and never the host's filesystem by default. There is no filesystem access that does not name an environment.
- If execution is impossible due to insufficient privileges, it is a runtime error, and the cause must be reported in a diagnosable form.
- Within a `container` environment, the part of the filesystem and network boundaries that reaches past the container — the host paths it may read or write, and the networks it may reach or be reached from — is decided by its run options, and is described by its access set (10.11), together with the secrets it is given. A container given `egress` reaches only the destinations it lists (10.12). An access constraint bounds it statically, and `envs files`, `envs network`, `envs access` and `envs secrets` (11.4) list it.

Security requirements:

- Implementations must not output credentials or secret values in plaintext to logs.
- Implementations may record command execution requests with the minimum auditable information (environment kind, target, exit status).

### 10.8 Responsibilities for Absorbing Environment Differences

In this specification, absorbing environment differences refers to the responsibility of making the same Lask program deployable to different execution infrastructures while preserving its meaning.

Responsibilities:

- Unify the return value and failure contract of the command execution API (`run`) across environments.
- Standardize the observation interface for exit codes, stdout, and stderr.
- Map environment-specific failures to the common error classification of this specification (Chapter 14).
- To the extent possible, internalize implementation differences such as retries and connection initialization, and do not leak them into language-level semantics.

Non-responsibilities:

- Complete absorption of shell dialect differences themselves is not required.
- Semantic differences of external tools specified by the user (behavioral differences of the commands themselves) are outside the responsibility of this specification.

Example:

```lask
showLocal() = $[#local] pwd

showDocker() =
  $[#alpine:3.20] pwd

showBuilt() =
  $[#./infra/Dockerfile(context = ".")] pwd
```

### 10.9 Command Dispatch

Dispatch determines the environment of a command execution expression that carries no environment specification (6.6), from the programs its command string invokes. It is performed during static expansion (7.6) and never at run time.

Dispatch is a lexical procedure over the command string as written. It is not an interpretation of shell syntax: beyond the structure enumerated below, no dialect-dependent construct is given meaning, and 6.6's position that the specification prescribes only the evaluation procedure of the command string is otherwise unchanged.

Determinacy principle:

- Dispatch decides only where the command words are determined by the text alone, and selects nothing everywhere else. It may fail to determine an environment for a command string whose programs are obvious to a reader; it must never determine one from a construct it cannot read.
- Selecting nothing is `E-TYPE-COMMAND-NOENV` (7.7), so an incomplete analysis costs an explicit environment specification, never a command running where the author did not intend.

Input:

- The procedure operates on the command string before interpolation, after the lexical normalization of 6.6 (leading and trailing whitespace removed, continuation lines joined). The braces of a braced command are not part of its command string.
- Each interpolation `#{...}`, and each raw hole `#!{...}`, is one opaque character, belonging to no other class. A hole may expand to any text, so no analysis may look through one.

Regions and segmentation:

- **Quoted regions.** A `'` opens a region ending at the next `'`; a `"` opens a region ending at the next unescaped `"`. A character preceded by `\` is literal. Nothing inside a quoted region is a separator or opens a region.
- **Nested regions.** A command substitution `$(` to its matching `)`, a backquoted substitution `` ` `` to the next `` ` ``, and a grouping `(` to its matching `)` each open a nested region. Its content is segmented by these same rules and contributes its own command words; in the enclosing text the region occupies part of one word.
- **Separators.** Outside quoted and nested regions, `&&`, `||`, `|`, `;`, `&`, and a newline are separators, matched longest-first. The text between two separators, before the first, or after the last, is a **segment**.
- **Redirection operators.** An `&` that immediately follows `>` or `<`, or immediately precedes `>`, and a `|` that immediately follows `>`, belong to a redirection operator (`>&`, `<&`, `&>`, `>|`, as in `2>&1`) and are not separators: they are ordinary characters of the word they stand in. Nothing else of a redirection is given meaning.
- If a quoted or nested region is not closed before the end of the string, the command string is not analysable: dispatch selects nothing, and the diagnostic must state that the string could not be segmented rather than that no command was declared. Such a string is usually already `E-TYPE-COMMAND-SYNTAX` (6.6), which is reported first; dispatch reaches it only where the shell syntax check does not, as with a quotation character in a comment.

Words and command words:

- A **word** is a maximal run of characters containing no whitespace that lies outside a quoted or nested region. Whitespace inside `'...'`, `"..."`, `$(...)` or `` `...` `` does not divide a word, and an interpolation hole never divides one.
- Within a segment, leading whitespace is skipped; then zero or more **assignment words** are skipped, an assignment word being a word whose text before its first `=` is non-empty and matches `[A-Za-z_] [A-Za-z0-9_]*`; the next word, if any, is that segment's **command word**. A segment with no such word contributes nothing.

Candidates:

- A command word is a **candidate** when it contains no quotation character, no `\`, no interpolation hole, and no nested region, and contains no `/`. A path such as `/usr/bin/npm` is therefore never a candidate: matching is on the word as written and never on a basename.
- No further restriction is placed on its text. Command words are declared as string literals (Chapter 5), so candidacy need not anticipate what a program may be called.
- A candidate **matches** when its text is identical to a command word of the module — one it declares or one it imports (Chapter 5). Matching is exact; no normalization is applied. A word matching none is neutral: it neither selects nor prevents selection.
- A neutral word in a command string whose environment is selected runs in that environment, where it must be a program of its own. Where its text lies close to a command word of the module (the distance of 14.3's correction candidates), it is likely that word misspelt, and the advisory `W-COMMAND-MISSPELT` (14.2) names it with the candidates: `$ pyhton -m venv .venv && pip install -r req.txt`, given the Python image's declaration below, runs, but is reported. It changes nothing about selection.

Selection:

- Let `D` be the sequence of the command declarations of the matched candidates, in order of occurrence. For an imported word, its declaration is the one in the module that declared it.
- If `D` is empty, dispatch selects nothing.
- Selection compares the **source** of each declaration's environment, which is determined from the text alone: a literal environment expression — all of its arguments literals, or lists and tables of literals — is its own source, whether written in the declaration or reached through top-level bindings, and two such are compared by structural equality (8.8); otherwise the source is the last top-level value binding reached from the declaration, if any; and otherwise it is the declaration itself.
- If every element of `D` has the same source as the first, dispatch selects the environment of the first. That environment is evaluated when the command runs (Chapter 5); what dispatch decides statically is which declaration supplies it.
- Otherwise it is a static error (`E-TYPE-COMMAND-CONFLICT`), whose diagnostic must name at least two of the conflicting command words with their environments.
- Selection is unanimity, not majority: the number of times an environment is named plays no part, and order plays none either. Two declarations naming the same literal environment, or the same binding, do not conflict. Two declarations whose environments are separate calls do, even when the calls would return equal values, because that is known only by running them; listing both words in one declaration, or declaring both on one binding, says what the text could not.
- `#local` participates on equal terms. A command string invoking both a program registered on `#local` and a program registered on a container therefore conflicts, and the author states the environment explicitly. A command string is one process in one environment, so a string claiming both must say which it means.

Undeterminable command words:

- A command word containing an interpolation hole cannot be resolved before execution. It is not a candidate and contributes nothing; if no other candidate matches, the expression is `E-TYPE-COMMAND-NOENV`, and the diagnostic must state that the command word is not statically determinable.
- Dispatch is never attempted at run time on the interpolated string. An environment not determined statically is neither enumerable (11.4) nor pinnable (10.3).

Examples, given `command { "go" } on #golang:1.25`, `command { "node", "npm", "npx" } on #node:20.20.2-alpine3.23`, `command { "python", "pip" } on #python:3.12.14-alpine3.24`, and `command { "ls" } on #local`:

| command string | command words | selection |
| --- | --- | --- |
| `go test -v ./...` | `go` | `#golang:1.25` |
| `go test ./... 2>&1 \| tee log` | `go`, `tee` | `#golang:1.25` |
| `cd web && npm ci && npm test` | `cd`, `npm`, `npm` | the Node image |
| `pip install -r req.txt && python -m unittest` | `pip`, `python` | the Python image |
| `FOO=1 PATH=/x npm ci` | `npm` | the Node image |
| `MSG="hello world" npm ci` | `npm` | the Node image |
| `npm ci --prefix $(pwd)/web` | `npm`, `pwd` | the Node image |
| `ls dist` | `ls` | `#local` |
| `` `which go` test `` | none (the first word contains a nested region) | nothing |
| `sudo go build` | `sudo` | nothing |
| `env FOO=1 go test` | `env` | nothing |
| `#{bin} -chdir=infra init` | none (undeterminable) | nothing |
| `ls dist && npm publish` | `ls`, `npm` | `E-TYPE-COMMAND-CONFLICT` |

### 10.10 Container Engine

A container environment runs on a container engine: the store that holds the images of 10.3 and runs the containers of 10.5.

Selection:

- The engines an implementation drives are listed below. The process environment variable `LASK_CONTAINER_ENGINE` selects one by name (`LASK_CONTAINER_ENGINE=podman`), in any case.
- When `LASK_CONTAINER_ENGINE` is unset or empty, the engine is the first of `docker`, `podman` and `nerdctl` whose client is found on `PATH`, and `docker` when none is.
- A value that names no engine is not a static error. A program that runs nothing in a container runs; anything that needs the engine fails with `E-IO-ENV-RESOLVE`, whose diagnostic quotes the value and lists the engines.
- The selection is a property of the machine, not of the program: a project file does not name an engine, and the same program and lock file run on any of them. A pinned digest names the same image on every engine (10.3).

Engines:

- This implementation drives an engine through its Docker-compatible client, run as a subprocess: `docker` (Docker Engine), `podman` (Podman, rootful or rootless), and `nerdctl` (containerd, with BuildKit for recipes). The client is found on `PATH` under the engine's name.
- Each operation of 10.3 to 10.5 means the same on every engine. Where the clients differ, the implementation absorbs the difference (10.8):
  - Whether the engine can be reached is asked of the engine, not of the client: `docker version` for Docker, and the engine's information for the others.
  - A registry reference is read as Docker reads it, a name with no registry being on Docker Hub. Podman resolves such a name through its own configuration, which may name other registries or none, so it is pulled by its Docker Hub name.
  - A failure of the engine itself — the container never ran — is `E-IO-ENV-RESOLVE`, and never taken for the exit code of the command (8.7). Docker and Podman report it with exit code 125; nerdctl with exit code 1 and a fatal log line, which is what tells it apart.
  - The variables of the `env` option are given to the client by name, as 10.2 requires, except those the client reads itself (10.2), which differ by engine and are given in a file (`--env-file`), which the three clients take alike.
- A client that runs the engine elsewhere and does not pass its own environment on — such as a nerdctl that runs inside a virtual machine on macOS — cannot receive a variable by name, and a value of `env` given that way does not reach the container. Such a client is outside what this implementation supports for `env`.

### 10.11 Access Constraints

An access constraint bounds the host files and the networks that the commands of what it covers may reach, the connections they may accept, the secrets they may be given, and the kinds of environment they may run in. It is written on a declaration, a function or a value, or on a module (Chapter 5), by its fields or by the name of an access declaration, and is checked statically: a program that might exceed one is rejected before anything runs, and a program with no constraint is unaffected. What static verification lets run is held to it once more as it runs (Run-time cross-check, below).

```lask
within { outbound: false, volumes: false }

node = #node:24.21.0-alpine3.24{ base_access: { ".": "ro", "dist": "rw" }, network: "none" }

// Builds into dist; nothing else under the base directory is written.
build(): String within { files: { ".": "ro", "dist": "rw" } } = do {
  $[node] npm run build
  read_file("dist/manifest.json", node)
}
```

Uses:

- A **use** of an environment is a command execution expression (6.6), a call of `run` (15.5), a call of a filesystem function (15.11), or a call of `with_container` (15.5), which starts a container of the environment it is given. Its environment is the one it names, or for a command whose environment dispatch selected (10.9), the environment of the command declaration that supplied it.
- Writing an environment is not a use, and neither is binding one, passing one, or declaring a command on one. `host = #local` and `command { "uname" } on host` reach nothing until a command runs there.

Access sets:

- The **access set** of a use describes what its container reaches past itself, and what it is given. It has five components. The first four are read from the run options of its environment:
  - `files`: a table from paths relative to the base directory to `"rw"`, `"ro"` or `"none"`, read from `base_access` (10.2): `{".": "rw"}` when it is not given, `{".": m}` when it is the mode `m`, and the table when it is one.
  - `volumes`: the host paths and named volumes the `volumes` option mounts, each with `"rw"` or `"ro"`. This implementation reads an entry as `[<source>:]<target>[:<options>]`: a source beginning with `/` is a host path; a source beginning with `.` is a host path relative to the base directory, which lask makes absolute there (10.2); any other source is a named volume; and an entry with no source adds nothing, since an anonymous volume holds nothing from the host. A path is read normalized, its `.` and `..` components resolved as written: `/tmp/cache/../../home/me/.ssh` is `/home/me/.ssh`, and `./data/../src` is `./src`. The mode is `"ro"` when the options include `ro`, and `"rw"` otherwise.
  - `outbound`: `none`, the entries of `egress`, `default` or `host`. It is the entries of `egress` when `egress` is given (10.12). Otherwise it is read from `network`: `none` for `"none"`; `host` for `"host"`; `default` when it is not given, for `"bridge"` and `"default"`, and for any other name of a network (letters, digits, `_`, `.` and `-`, beginning with a letter or digit); and `host` for any other value, such as one naming another container's or a namespace's network (`container:<name>`), whose reach is not known.
  - `inbound`: the host addresses and ports the entries of `publish` open. This implementation reads an entry as `[[<ip>:][<hostPort>]:]<containerPort>[/<proto>]`, an IPv6 address in brackets, a port as a range where it is one: it opens the host ports it names, or ports the engine chooses when it names none, on its address, or on every interface of both families, `0.0.0.0` and `::`, when it names none. An entry it does not read this way opens any port on every interface.
- The fifth, `secrets`, is read from the values the use is given (Secret flow, below): the secrets that reach it, each with the **channel** by which it does:
  - `env <NAME>`: in the value of the variable `NAME` of the `env` option.
  - `option <name>`: in any other run option, or in a key of `env`. These are given to the engine client on its command line (10.10).
  - `command`: in the command string of a command execution expression, of `run`, or of a command run in a `with_container` session. Lask puts the command string on no command line (10.2), but what it interpolates becomes the arguments of the programs it runs, which on Linux the host reads from its process list, as it reads every container process's.
  - `file`: in an argument of a filesystem function (15.11), which writes it, or names a path by it.
- No other run option enters an access set. `base_mount` moves the base directory without widening what reaches it, and `read_only`, `tmpfs`, `cap_drop`, `dns`, `dns_search` and `add_hosts` stay inside the container or the network it is already on.
- `egress` enters the access set, and must be static as `network` must (Resolution, below).
- A run option that reaches past the container in another way — a device, a privilege, a namespace of the host — must not be provided unless this section gives it a place in the access set.
- A use in `#local` reaches everything its process can (10.7). Its access set is unbounded in `files`, `volumes`, `outbound` and `inbound`; its `secrets` are read as for any other use.
- So is a use that mounts a host path that gives a container what the host has, whatever its mode: the root, `/`; the kernel's interfaces, `/proc`, `/sys` and `/dev`, and what is under them; the socket or the state of a container engine, which starts any container with any option (`/var/run/docker.sock`, `/run/docker.sock`, `/run/containerd`, `/run/podman`, `/var/lib/docker`, `/var/lib/containerd`, `/var/lib/containers`, the directory `/run/user/<uid>` for any user id, where a rootless engine keeps its socket, and any path ending in `/docker.sock`, `/podman.sock`, `/containerd.sock` or `/buildkitd.sock`); the host's configuration and root's home, `/etc`, `/root` and `/boot`; and any directory that holds one of those, such as `/var/run` or `/run/user`. A path relative to the base directory gives what the host has when, normalized, it climbs out of the base directory, since where it then lands depends on where the base directory is, or when it ends in one of those socket names. Paths are read normalized, as above, and no link is followed: a link is followed when the command runs (10.2). A constraint that admits the volume does not make it less than the host, so it is within no constraint that gives `files`, `volumes`, `outbound` or `inbound`, and it is counted as `local` by `runs` (below).

Constraints:

- An access constraint is written as an `AccessSpec`, or by the name of an `AccessDecl` that gives one, or as the conjunction of such terms joined by `&` (Chapter 5), each of which is a constraint of its own, checked as written. Its fields bound the components of the same name, and `runs` the kind of environment of each use:
  - `files`: `"rw"`, `"ro"`, `"none"`, or a table of them, as `base_access` takes them (10.2), with `"."` required.
  - `volumes`: `false`, admitting none; `true`, admitting any; or a table from host paths (absolute, normalized as for `base_mount`) and volume names to `"rw"` or `"ro"`. A host path relative to the base directory is a key of no table, and only `true` admits it.
  - `outbound`: `false`, admitting no network; `true`, admitting any network but the host's; or an array of egress entries, written as `egress` takes them (10.12), admitting a use whose `egress` only lists destinations they cover.
  - `inbound`: `false`, admitting no published port; `true`, admitting any; or an array of host addresses a port may be published on, each `<addr>` or `<addr>:<port>`, the port a range where it is one (`"127.0.0.1:8000-8010"`). An address is an IPv4 address or an IPv6 one, in brackets when a port follows it (`"::1"`, `"[::1]:8080"`); `0.0.0.0` and `::` are written to admit every interface of their family. Only where a port is opened is bounded, not who may connect to it.
  - `secrets`: `false`, admitting none, or an array of names, written as identifiers (`[key, token]`), admitting the secrets bound to them, and those only in `env`. A name is one of the secret bindings (6.10) of what the constraint covers: for a function's constraint, a `!!`-marked parameter of the function or a `!!`-marked binding in its body; for either, a top-level value of the module that is a secret binding. A binding through `mark_secret` (`a = mark_secret(e)`) is one, as 6.10 makes it. Any other name is `E-TYPE-WITHIN-SPEC`. A secret of another module is named by binding it, marked, to a name of this one.
  - `runs`: `false`, admitting no use at all, or a non-empty array of the kinds of environment (10.2) a use may run in, `"local"` and `"container"`. A use in `#local` runs in `local`, and so does one in a container whose volume gives what the host has (Access sets, above); any other use in a container runs in `container`.
- The values follow one rule: a field not given leaves its component unbounded, `false` admits nothing, `true` admits anything a container can be given, and an array or table admits what it lists. `files` alone is written with modes, as `base_access` is, and `secrets` and `runs` take no `true`, which would be no bound.
- Every value is a literal, containing no interpolation, and `within {}` constrains nothing. Any other field or value is `E-TYPE-WITHIN-SPEC`.
- An access set is **within** a constraint when each component the constraint bounds is:
  - `files`: for `"."` and for every key of either table, the mode the access set gives the path is no wider than the mode the constraint gives it, both read by the longest key that is the path or an ancestor of it (10.2), where `"none"` < `"ro"` < `"rw"`. Modes change only at keys, so these paths are enough.
  - `volumes`: anything, when the constraint gives `true`; otherwise every host path is the key, or under a key, of a host path the constraint gives a mode no narrower than its own; every named volume is a key of its own with such a mode. Paths are compared by their components, normalized (Access sets, above), so a path that climbs out of a key with `..` is not under it. A symbolic link on the host is not followed: the check bounds the paths a program names, and a link that leads from them to what the host has is refused when the command runs (10.2).
  - `outbound`: no wider, where `none` < the entries of `egress` < `default` < `host`, `false` admitting `none` and `true` admitting `default`. A use's `egress` is within an array the constraint gives when each of its entries is covered by one of the array (10.12, Entries), within `true` whatever it lists, and within `false` when it lists nothing, since it then reaches nothing. Two arrays are compared only by coverage, so `["*.github.com:443"]` admits `egress: ["api.github.com:443"]` and not the reverse.
  - `inbound`: anything, when the constraint gives `true`; otherwise every address each entry of `publish` opens a port on is an address of the array, compared as addresses, whose port, when it gives one, holds every host port the entry opens. An entry whose host ports the engine chooses is admitted only by an address the array gives with no port, and one that names no address only when both `0.0.0.0` and `::` are given.
  - `secrets`: none when the constraint gives `false`; otherwise every secret is bound to one of the names the constraint gives (Secret flow, below), and reaches the use by the channel `env`. The channels `option`, `command` and `file` are within no constraint that gives `secrets`, and a secret bound to no name — one marked by a `mark_secret` that no binding takes — is within none either.
- A use is within `runs` when its kind of environment is one the array gives. A constraint that gives `runs: false` is exceeded by every use, whatever its environment, whether it is resolved or not, and whether a parameter gives it or not.
- The access set of `#local` is within no constraint that gives `files`, `volumes`, `outbound` or `inbound`, whatever their values: the host cannot be bounded by any of them. Its `secrets` are checked as any use's, and `runs` as above, so `runs: ["container"]` excludes the host without bounding anything else.
- The constraint a declaration is checked against is the module constraint of its module together with its own, if it has one. An access set is within it when it is within both, so a function's constraint can narrow its module's and never widen it. Where either is a conjunction (Chapter 5), it is within each of its terms; a use that exceeds or cannot be shown to stay within a term is reported for that term, by its name where it is written by one (`within Offline`), and by its fields otherwise.

Resolution:

- A declaration **reaches** the uses written in it, in the lambdas written in it included, and those its references reach: each top-level declaration it references, in any module, whether or not it is ever called. Reachability over-approximates as enumeration does (11.4).
- The environment of a use is determined from its expression, without evaluating it. What it can be is determined by these forms; anything else is **unresolved**:
  - a head (6.7), or a reference to a top-level value binding, which is what that binding's expression can be;
  - a local binding, which is what its expression can be, and a branch of an `if` or a `case`, which is what any branch can be;
  - an entry of a map or record literal, or of a top-level binding of one: the entry, when it is named by a literal key, and any entry otherwise;
  - a call of a top-level function: what any result expression of its body can be, with its parameters resolved at that call;
  - `runnable(e, ...)` and its sugar `#head{...}` (6.7): what `e` can be, with the options given;
  - the session `with_container` gives its body, a lambda or a top-level function named: what the call's first argument can be;
  - a parameter, resolved at each call (below).
- The access set of a resolved environment is read from the options it is given. An option that does not enter an access set may be any expression; one that does — `base_access`, `volumes`, `network`, `egress` and `publish` — must be **static**: a literal containing no interpolation, `null`, an array or table literal of static values, a reference to a top-level value binding whose expression is static, a parameter, resolved at each call, or an expression that **only computes**. Any other expression leaves the access set unresolved.
- An expression only computes when it, and every top-level declaration it reaches, reaches no effect (Chapter 5: no command execution, filesystem, diagnostic output, nondeterministic generation, waiting or standard input), reads no variable of the process (15.9) and awaits nothing (6.3), and every local it reads is static. Its value is the one evaluating it gives, as a run would evaluate it; one whose evaluation fails, or takes more than 1,000,000 steps, is not static. A step is the evaluation of one expression of the core program (Chapter 8), and each element or character of a string, array or map that an interpolation or a built-in function produces; the bound is counted in steps rather than in time so that whether an expression is static is the same on every machine and under any load. A run is not bounded. So is the result of a call of a top-level function that only computes, and a field of a record or table literal that only computes, whatever the other fields are: a library that builds its run options with functions, such as `mount(config_dir, "/root/.aws:ro")`, is read as the run would read them.
- A use whose environment or static options depend on a parameter of the declaration it is written in is **parametric**. It is resolved at each call of the declaration from the argument given there, or the default of a keyword parameter not given, by the same rules; an argument that is a parameter of the calling declaration leaves it parametric in that one, so resolution proceeds outward through the calls.
- A call of a parameter of function type — directly, or by a built-in function that calls the function it is given — reaches the uses of the argument given at each call: those of a lambda, of a top-level function named, or, for a parameter of the calling declaration, those resolved further out.
- A use that reaches the function invoked by `run` or `eval` (11.2) still parametric is resolved from the command line, before anything is evaluated: the arguments given there, and the defaults of the keyword parameters not given. A parameter of type `Environment` or `Runnable` takes its default, since none can be given there (11.2).
- A call that comes back to a function being resolved is resolved again with what it gives the parameters: each can then be what either call gives it, and is static only where both give the same value, until a call adds nothing.
- A function whose uses are parametric, referenced other than by a call or as an argument of a call of a top-level function — stored in a value, returned, or given to a built-in function — leaves them unresolved where they would be resolved. When a constraint covers them, the reference is `E-TYPE-WITHIN-UNPROVEN`: the function is to be called by name. A constraint covers them both where the function is covered and where a covered declaration reaches a top-level value the function is stored in (`r = { go: run_in }` called as `r.go(e)`); a local binding of it is followed to its calls as any local binding is.
- A built-in function that uses an environment (Uses, above) named other than by a call — bound to a name (`f = run`), stored in a value, returned, or given to a function — is not followed to what it is called with. When a constraint covers the reference, it is `E-TYPE-WITHIN-UNPROVEN`, whichever components the constraint bounds: the function is to be called by name, in a lambda where a function is wanted. Under `runs: false` it is `E-TYPE-WITHIN-EXCEEDED`.

Secret flow:

- What reaches a use is tracked from the expressions that give it, without evaluating them. A secret **originates** at a secret binding (6.10) and at a call of `mark_secret` (15.9), and at nothing else: a value read with `get_env` is not a secret here unless it is bound to a `!!`-marked name, since whether a variable holds a secret reference (9.8) is known only when it is read. The secret is named by where it originates: `main.lask: token` for a top-level value, `main.lask: deploy --key` for a keyword parameter, `main.lask: deploy key` for a positional parameter or a local binding, and `main.lask:12 mark_secret` for a call.
- A binding whose value is `null`, as far as it is known statically, originates nothing, since an absent secret has no text (6.10). Nor does one whose value carries a secret already: it is that secret marked again, as a library marks the credential it is given, and it is named where it was first marked.
- A secret is **bound** to each name it is bound to by a secret binding on its way: where it originates, and each binding that marks it again. A secret given to a `!!`-marked parameter is bound to that parameter, so a function that takes a secret names it by its own parameter, and a module by its own value, whichever binding the secret came through first. A secret given to an unmarked parameter is bound to no name of the function it is given to.
- An expression **carries** the secrets of what it is built from:
  - a reference to a binding carries what the binding's expression carries, and a secret binding its own secret as well;
  - an interpolation, an operator, an `if` or a `case` carries what any part does;
  - an array carries what any element does; a record or map literal keeps what each entry carries, and an access to it by a literal key carries that entry's, and by any other key what any entry does;
  - a call of a top-level function carries what its result expressions carry, with its parameters given what the arguments of that call carry, as a parametric use is resolved;
  - a call of a built-in function carries what any of its arguments does, and a parameter of a lambda given to one carries what the other arguments do;
  - except that the functions a table of variables is built with keep what each entry carries: `merge` keeps the entries of both tables, the later winning; `from_entries` of `entries` of a table, filtered or not, keeps that table's entries, one filtered out included; `reduce` over an array that is statically empty is its initial value; and `cast` keeps what its argument carries. The entries of a table that is static are known as well.
- An expression whose static type is `Bool`, `Number`, `Null` or `Void` carries nothing, whatever it is built from: what it can tell of a secret is not the secret. A program can still work out a secret from such answers, by comparing it piece by piece: `secrets` bounds where a secret is given, and is not a proof that nothing about it is.
- The result of a use carries nothing: what a command writes, or a file holds, is not followed.
- The `secrets` component of a use is what the expressions it is given carry: the options of its environment, as resolved above, and its command string or its arguments. It is **unresolved** when its environment is, or when one of these expressions calls a function value that is not resolved, which may carry anything. A secret given in a table of `env` whose keys are not static still reaches the use by the channel `env`.
- What depends on a parameter is resolved at each call, from what the argument carries, as a parametric use is. A parameter of the function invoked by `run` or `eval` carries nothing unless it is `!!`-marked: the command line gives a secret only to a parameter that says it takes one.

Checking:

- For every declaration covered by a constraint, every use it reaches is checked against the constraint the declaration is checked against. A use whose access set is resolved and is not within it is `E-TYPE-WITHIN-EXCEEDED`. A use whose access set is unresolved is `E-TYPE-WITHIN-UNPROVEN`: a constraint holds only of what is shown to hold it. Under `runs: false` it is `E-TYPE-WITHIN-EXCEEDED`, since no environment would be within it.
- A parametric use is checked at each call that resolves it, and at the invocation that resolves it from the command line.
- Whether or not a constraint covers it, a secret that reaches a use by the channel `option` or `command` is the advisory `W-SECRET-COMMAND-LINE` (14.2), placed where the secret enters the option or the command string, or, when it enters through a parameter, at the call that gives it. The diagnostic names the secret and the use, and suggests giving the value in `env`, to a program that reads the variable itself: expanded into a program's arguments by the shell (`--password "$PASSWORD"`), it is on that program's command line all the same.

```lask fragment
alpine = #alpine:3.22.2
sealed = #alpine:3.22.2{ network: "none" }

release_of(e: Runnable): String within { outbound: false } =
  $[e] cat /etc/alpine-release

ok(): String = release_of(sealed)
bad(): String = release_of(alpine)   // E-TYPE-WITHIN-EXCEEDED: network default, at this call

// E-TYPE-WITHIN-UNPROVEN: the network is read from outside the program.
probe(): String within { outbound: false } =
  $[runnable(alpine, network = get_env("NET"))] true
```

```lask fragment
access Contained = { runs: ["container"] }
access Pure = { runs: false }
access Loopback = { inbound: ["127.0.0.1", "::1"], outbound: false }

// E-TYPE-WITHIN-EXCEEDED: it runs in local.
kernel(): String within Contained = $[#local] uname -s

sum(xs: Array<Number>): Number within Pure = reduce(xs, 0, \(a: Number, x: Number) -> a + x)

serve(): String within Loopback =
  $[#nginx:1.27{ publish: ["127.0.0.1:8080:80", "[::1]:8080:80"], network: "none" }] nginx

// E-TYPE-WITHIN-EXCEEDED: a port is published on 0.0.0.0:8080, and on :: too.
open_to_all(): String within Loopback =
  $[#nginx:1.27{ publish: ["8080:80"], network: "none" }] nginx
```

```lask fragment
token!!: String = get_env("TOKEN")
other!!: String = get_env("OTHER")

aws(key: String) = #amazon/aws-cli:2.31.9{ env: { "AWS_SECRET_ACCESS_KEY": key } }

whoami(--key!!: String = get_env("AWS_SECRET_ACCESS_KEY")): String within { secrets: [key] } =
  $[aws(key)] aws sts get-caller-identity

// Bound to v here, whatever the caller calls it.
show(v!!: String): String within { secrets: [v] } = $[#alpine:3.22.2{ env: { "V": v } }] true
ok(): String = show(token)

// E-TYPE-WITHIN-EXCEEDED: main.lask: other is not one of the names given.
pick(): String within { secrets: [token] } = $[#alpine:3.22.2{ env: { "T": token, "O": other } }] true

// E-TYPE-WITHIN-EXCEEDED: main.lask: leak --key is given in the command string.
// It is W-SECRET-COMMAND-LINE as well, constraint or not.
leak(--key!!: String = get_env("AWS_SECRET_ACCESS_KEY")): String within { secrets: [key] } =
  $[#alpine:3.22.2] echo #{key}
```
- Checking is part of static verification (Chapter 7), and is made by `check`, `run`, `eval`, `repl`, `cmd` and `lsp serve` before anything runs. The diagnostic is placed in what the broken constraint covers: for a parametric use, at the call that resolved it; for a use written in the covered declaration, or for a module constraint in the module, where the use is written; and for one reached through a call, at the call in the covered declaration, or the last call in the module, that leads out of it, since the declaration called keeps to its own constraints. Uses reached through one call are reported there once. It names the constraint, the declaration covered by it, the declarations through which the use is reached (`bad → release_of`), where the use is written, and the component that exceeds or cannot be determined, with its value as written.
- `cmd` checks the environment of the command word it runs against the module constraint of the module that declares the word, before it runs; declaring the word is not a use, so `check` does not.
- A constraint bounds the commands of a program. It does not bound `sync` (11.7), which runs no task: what a build of a recipe reaches is fixed by 10.3, and its probe runs only `command -v`.
- What is not covered by a constraint is checked by nothing here, and any expression may give its options, as 10.2 allows.

Implication:

- A constraint **implies** another when every access set within the first is within the second, and every secret it admits the second admits. It is decided component by component, each a small order or a list compared by coverage:
  - `files`: for `"."` and every key of either, the mode the first gives the path is no wider than the second gives it, a constraint without `files` giving `"rw"` to every path;
  - `volumes`, `outbound` and `inbound`: each entry the first lists is covered by one entry of the second, as an entry of a use would be (Constraints, above); `true`, or the field left out, admits what any list does, except that `outbound` left out admits the host's network, which `true` does not;
  - `secrets` and `runs`: what the first admits is among what the second admits, secrets compared by the names they give.
  - A use that reaches the host (Access sets, above) is within a constraint only when it gives none of `files`, `volumes`, `outbound` and `inbound` and its `runs` admits `local`; so the first implies the second only when, if the first admits such a use, the second does as well. A constraint that admits no use implies every constraint.
- The terms a declaration is checked against **admit no use** together when neither every term admits a use that reaches the host nor every term admits a use in a container, since a container that reaches nothing is within every term that admits a container.
- Each is advised, without reading what the constraints cover (14.2):
  - `W-WITHIN-EMPTY`: the terms a declaration is checked against admit no use together, and none gives `runs: false`, which says so on purpose. It is placed at the declaration's own constraint, or at the module's when that alone admits none. `{ runs: ["local"] } & { outbound: false }` is one: the host is within no constraint that gives `outbound`.
  - `W-WITHIN-REDUNDANT`: a term is implied by another term the same declaration is checked against, the module's included, so it adds nothing. Of two that imply each other, the later is reported. A term written by the name of an access declaration that is a conjunction is one term. It is placed at the term, and is not reported where the terms admit no use.

Run-time cross-check:

- Static verification shows that every use stays within the constraints that cover it. Each use is held to them once more as it runs, by what it is actually given, so that a fault of that verification refuses a use rather than lets it run.
- The constraints that **cover a use at run time** are those of each top-level declaration whose code is being evaluated when it starts: each function call in progress, a top-level value being evaluated, and the declaration that writes the lambda being run, wherever the lambda was passed or stored. A computation started with `async` (6.3) is covered as the code that started it. What `cmd` runs is covered by the module constraint of the module that declares the word (Checking, above). Each of these declarations reaches the use (Resolution, above), so a use is within every constraint that covers it at run time when static verification has shown it within those that cover it.
- The access set of a use is read from what it is given as it starts: for a use in `#local`, the whole host; for a container, the arguments the engine client is given to start it (10.10), read with no regard to the run options they were made from. The mounts of the base directory give `files`; any other bind mount, and each volume, gives `volumes`; the network the container is placed on gives `outbound`, the entries of `egress` for one placed beside the proxy (10.12); and each published port gives `inbound`. An argument that reaches past the container in a way no access set has a place for is within no constraint. A command run in a `with_container` session (15.5) is read as the container of the session was when it started.
- `secrets` is not checked again: what reaches a use is not followed at run time (Secret flow, above).
- A use that is not within a constraint that covers it at run time does not start, and is `E-RUNTIME-WITHIN-MISSED`. The diagnostic names what the use reaches, the constraint as it is written and what it covers, the component, and the declared functions through which the use is reached, and says that static verification should have refused it: it reports a fault of this implementation. Neither `try` (6.9) nor a function that catches or waits through failures (15.7) sees it, and the run ends with it.
- A use that no constraint covers at run time is not checked.

### 10.12 Egress

`egress` lets the commands of a container reach the destinations it lists, and nothing else. It is enforced by where the container is placed, not by what its programs choose to do: the container is on a network with no route out, and the only way out is a proxy Lask runs, which forwards a connection only to a listed destination.

```lask
npm = #node:24.21.0-alpine3.24{ egress: ["registry.npmjs.org:443"] }

fetch(): String within { outbound: ["registry.npmjs.org:443", "*.github.com:443"] } =
  $[npm] npm ci
```

Entries:

- An entry is `<host>:<port>`. The port is a decimal number from 1 to 65535 and is always written.
- `<host>` is one of:
  - a domain name, compared without regard to case and to a trailing `.`; an internationalized name is written in its ASCII form (`xn--...`);
  - a domain whose leftmost label is `*` (`*.example.com`), which covers every name ending in `.example.com`, at any depth, and not `example.com` itself;
  - an IPv4 address, or an IPv6 address in brackets (`[2001:db8::1]:443`).
- `*` alone, an address range, a port range, a scheme or a path is not an entry. A container that may reach anything leaves `network` at its default.
- An entry **covers** another when their ports are equal and its host is the same, or is a wildcard covering the other's host, which may itself be a wildcard of a longer name.
- An entry that is not of this form is `E-TYPE-ENV-CONSTRUCT` where `egress` is written as a literal, and `E-RUNTIME-VALUE` when the command runs otherwise.
- `egress` given an array admits exactly what it lists: an empty array, or one whose elements are all `null`, admits no destination, unlike the other list options (10.2). `null`, or no `egress`, leaves the network to `network`. So a restriction is narrowed by what is written, and widened only by writing nothing: a container that may reach anything is written without `egress`.
- `egress` is not given with `network` or `publish`: Lask provides the network, and a network with no route out publishes no port. Either is `E-TYPE-ENV-CONSTRUCT` where both are written as literals that give them, and `E-RUNTIME-VALUE` when the command runs otherwise, so that a library may pass both on from parameters that default to `null`.
- `#local` takes no `egress`, as it takes no option (10.2).

What a container given `egress` reaches:

- A TCP connection to a listed destination, through the proxy. The proxy is reached at the address the variables below give, and accepts `CONNECT <host>:<port>`, for HTTPS and any other protocol over TCP, and a plain HTTP request, whose destination is its host and port (80 when the request names none).
- Nothing else: no other address, no name resolution outside the container, no UDP, no ICMP, and not the host. A program that ignores the proxy, or is told to bypass it, fails to connect; nothing it does reaches past what `egress` lists.
- The proxy resolves the name of a destination itself, and connects to the address it resolved, so that a name answers once per connection. It refuses an address that is loopback, link-local (such as `169.254.169.254`), multicast or unspecified, unless the entry names that address. An address in a private range is reached when a listed name resolves to it.
- The proxy does not decrypt what it forwards: a TLS connection is between the program and its destination.
- A destination the proxy refuses is answered with `403` and a body naming it and saying it is not in `egress`, so that the program's own error shows why.

Variables:

- A container given `egress` is given these variables, unless its `env` sets them, which it may: setting them reaches nothing more.
  - `HTTP_PROXY`, `HTTPS_PROXY`, `http_proxy` and `https_proxy`: the address of the proxy, `http://lask-egress-proxy:3128`. The proxy is reached by that name and port in every container given `egress`, so that a program configured by other means, such as Java's system properties, can name it.
  - `NO_PROXY` and `no_proxy`: `localhost,127.0.0.1,::1`.
  - `NODE_USE_ENV_PROXY`: `1`, so that Node reads the variables above.
- No other variable is given. A program that reads its proxy from elsewhere, such as Java's system properties or ssh's configuration, is configured by whoever runs it.

Reporting:

- The proxy records each destination it refuses. Each destination refused while a command in a container given `egress` ran is a line of that command in the command execution log (12.3), on its stderr, `egress denied: <host>:<port>`, whether the command succeeded or not. A program sees nothing of it: the command's own result is as the command left it (8.7).

Lifetime:

- The network and the proxy a container is given are made when the first use that needs them runs, and are shared by every use of one invocation (`run`, `eval`, `cmd`, a `repl` session) whose `egress` lists the same entries, those running concurrently (6.3) included. A `with_container` session (15.5) keeps them as long as it is open.
- They are removed when the invocation ends, by an error, by the termination of 8.7 and by a signal (11.12) too. They are marked as Lask's and as the invocation's, and what an invocation that ended without removing them left is removed by its reaper (11.12) or by a later one on the same machine.

The proxy image:

- The proxy is an image this implementation names by a registry reference with a digest, the same for every program a given release of Lask runs. A program that requires it (10.3) has it materialized and recorded by `sync` (11.7) as any registry reference is, so that, as 10.3 requires, a run pulls nothing: a run that needs the proxy and does not find it is `E-IO-IMAGE-MISSING`. Another release may name another image, which `sync` then materializes; `sync --frozen` reports it as the change to the lock it is.
- An engine that cannot make a network with no route out cannot place a container as this section requires, and a use given `egress` does not run there: it is `E-IO-ENV-RESOLVE`, whose diagnostic says so. A use not given `egress` is unaffected.

This implementation:

- The proxy is built from `egress-proxy/` in the Lask repository and published as `ghcr.io/lask-task-runner/lask-egress-proxy`, signed, for `linux/amd64` and `linux/arm64`.
- For each distinct `egress`, it makes a network with no route out (`network create --internal`) and a network with one, and starts the proxy on both, given on the command line it is started with (`--network <inside> --network <outside>`): nerdctl cannot add a network to a running container, and Docker does not start one on its default bridge and another together, so the outside network is one Lask makes too. The proxy is found on the inside network as `lask-egress-proxy`: an alias of that network for Docker and Podman, and its host name for nerdctl.
- The container is started on the inside network only, so it has no route but to the inside network, and no capability to change that. Both networks and the proxy carry the label `io.lask.egress.owner=<host>:<pid>`, which is how what an invocation left is found: what a process on this host that is no longer running left is removed before an invocation makes its first.
- The digest a release runs is written in `src/Language/Lask/Runtime/EgressProxy.hs`, by the workflow that publishes the image. A build that names none, as one from source before the first publication, runs `egress` only with `LASK_EGRESS_PROXY_IMAGE` naming an image on the engine; that image is not materialized by `sync` or recorded in the lock, and it is for developing Lask, not for running a project.
- Docker, Podman and nerdctl all make such networks, so every engine of 10.10 runs `egress`.

## 11. CLI Specification

This chapter defines the external contract of the CLI.

### 11.1 Subcommands

The CLI must provide the following subcommands. Its help lists them in three groups, in this order.

Run tasks:

- `run`: executes the specified function. The evaluation result is not output to stdout (11.3).
- `eval`: executes the specified function and outputs the evaluation result to stdout. The syntax is identical to `run` (11.2).
- `cmd`: invokes a declared command (Chapter 5) in its declared environment (11.8).
- `repl`: provides an execution environment for interactively evaluating expressions and functions (11.9).

Set up the project:

- `sync`: fetches and verifies the external dependencies, materializes the container images the program requires, and writes the lock file, reporting its progress and listing what it resolved (11.7).
- `deps`: lists, graphs, adds and removes external dependencies (11.5).
- `envs`: lists the execution environments used by tasks, what the lock file resolves them to, what requires them, and whether each image is present, which programs tasks run in each, and what each reaches and is given (11.4).
- `secrets`: lists the secret references in the environment and checks that the stores they name can be read from (11.10).

Develop:

- `check`: returns static validation results.
- `fmt`: formats the project's `.lask` files in a single style, or checks that they are formatted (11.11).
- `lsp serve`: provides editor integration (Language Server Protocol) functionality (11.13). It ends on the `exit` notification with the exit code the Language Server Protocol gives: `0` after a `shutdown` request, and `1` without one.
- `otel serve` / `otel stop`: start and stop a local viewer to send the traces and the logs of runs to (11.13, 12.10, 12.11).
- `completion`: prints the shell completion script.
- `version`: prints the version.

Basic invocation syntax:

```text
lask <subcommand> [options]
```

Common options:

- `--module <path>`: specifies the target module for execution. When unspecified, it is `main.lask` in the execution directory or, when that has none, in the nearest directory above it that has one, so that a task can be run from any directory of its project. The directory of the entry module is the base directory, against which paths, the mount and `lask.json` resolve (10.5), not the execution directory, so a task behaves the same from anywhere in the project; diagnostics name the module relative to the execution directory (`../main.lask`). No `main.lask` up to the root is `E-CLI-USAGE`, as is a `--module` that names no file; `--module` is not looked for above. `fmt`, `deps`, `secrets` and `repl` do not need the module: without one, `fmt` formats the execution directory, `deps` works on its `lask.json`, `secrets` on the environment variables alone (11.10), and `repl` starts from an empty module (11.9).
- `--output <text|json|pretty-json>`: what is written to **stdout**: the evaluation result of `eval`, and the report of a command — the diagnostics of `check`, the tables of `envs`, `deps`, `secrets` and `sync`, the list of `fmt`, and help (11.6). `json` is compact JSON and `pretty-json` the same JSON indented. Its default is `json` for the evaluation result of `eval`, which is meant to be read by another program, and `text` for every report and for help. `run` and `cmd` write no result of their own (11.3), so it applies to them only for help.
- `--log-format <text|json>`: what is written to **stderr**: logs, the command execution log, diagnostics and execution events (Chapter 12). `json` is JSON Lines, one object per line (12.2). The default is `text`.
- The two are independent, one per stream, so that a CI job can read the logs of a run as JSON Lines while what it prints stays text, or the other way round.
- `--trace-id <id>`: specifies the execution trace identifier.
- `--summary` (`run`, `eval` and `cmd`): ends the run with a summary of it on stderr: how it ended, how long it took, and one row per command execution (12.9).
- `--otlp-endpoint <url>` (`run`, `eval` and `cmd`): sends the trace and the logs of the run to an OpenTelemetry collector over OTLP/HTTP (12.10, 12.11).
- `--no-color`: disables decorative colors in the output.
- `--help` / `-h`: displays usage. For `run` / `eval`, when a function name is given, the help of that function is displayed (11.6).

Minimal syntax per subcommand:

```text
lask lsp serve [--stdio | --tcp --port <n>]
lask otel serve [--detach] [--ui-port <n>] [--otlp-port <n>]
lask otel stop
lask check [--module <path>]
lask fmt [--module <path>] [--check] [<path> ...]
lask fmt --stdin [--check]
lask run [--module <path>] <function> [args ...]
lask eval [--module <path>] <function> [args ...]
lask run [--module <path>] [<function>] --help
lask eval [--module <path>] [<function>] --help
lask repl [--module <path>]
lask envs list [--module <path>] [<function>]
lask envs commands [--module <path>] [--verbose] [<function>]
lask envs files [--module <path>] [--verbose] [<function>]
lask envs network [--module <path>] [<function>]
lask envs access [--module <path>] [<function>]
lask envs secrets [--module <path>] [<function>]
lask sync [--module <path>] [--frozen] [--prune] [<function>]
lask deps list [--module <path>]
lask deps graph [--module <path>] [<name>] [--depth <n>]
lask deps add <name> (--git <url> [--rev <rev>] | --url <url>) [--module <path>]
lask deps rm <name> [--module <path>]
lask cmd [--module <path>] <command> [args ...]
lask cmd --help [--module <path>]
lask secrets list [--module <path>] [<function>]
lask secrets check [--module <path>] [<function>] [--read]
```

Policy on environment specification:

- Specification of the execution environment is performed only via in-language environment expressions (6.7). No option (`--env` etc.) is provided for specifying or overriding the execution environment from the CLI.
- Consequently, all execution environment specifications pass static validation (7.5, 7.7), and invalid heads or options never reach runtime environment resolution (10.4).
- To switch the execution environment per invocation, receive it via a function parameter of type `Environment` and pass it through to the command. Its image is whichever head the caller wrote (6.7): a CLI argument can supply a run option to such a function, never an image.
- There is no default execution environment (10.1). `cmd` (11.8) is no exception: it runs a declared command in that command's declared environment, and provides no option for choosing another.

### 11.2 Function Invocation

- The CLI calls functions directly. The function to call is specified as the first positional argument of `run` / `eval` (no `--function` option is provided).
- Function arguments are given as positional arguments and as keyword arguments in option form following common CLI conventions.
- The interpretation and decoding mode of arguments can be specified.

Function invocation syntax:

```text
lask run  [--module <path>] [--arg-decode <mode>] [lask options ...] <function> [args ...]
lask eval [--module <path>] [--arg-decode <mode>] [lask options ...] <function> [args ...]
```

- The invocation syntax of `run` and `eval` is identical. The rules of this section (function-name mapping, keyword arguments, binding, decoding) apply equally to both.
- When `--module` is unspecified, `main.lask` is the target. Therefore the minimal form is `lask run <function> [args ...]` / `lask eval <function> [args ...]`.
- Options of `lask` itself (`--module`, `--arg-decode`, `--output`, etc.) must be placed before the function name. **All tokens after the function name are interpreted as arguments to the function** (a boundary rule to prevent collisions between `lask` options and function keyword arguments). For a function in a namespace, the function name is its function path (below), and the boundary is after the path's last word.
- The sole exception to this boundary rule is `--help` (11.6). When `--help` appears after the function name as a standalone token, it is intercepted by the CLI and the help of the function is displayed instead of the function being called.
- `-h` is **not** intercepted after the function name, because it would collide with the short form of a single-character keyword parameter. `-h` is accepted only before the function name.
- For `cmd`, no token after the command name is intercepted, `--help` included: those tokens are the invoked program's own arguments (11.8). The help of the subcommand is obtained with `lask cmd --help`, with no command name.
- `--` after the function name ends the scan for `--help` and for keyword arguments: every following token is passed to the function verbatim as a positional argument, including one that begins with `-`. `--help=<value>` is likewise not intercepted and binds to the parameter `help` in the ordinary way.

Function-name and parameter-name mapping rules:

- All occurrences of `-` in function names and keyword argument names are replaced with `_` before name resolution (allowing kebab-case invocation). Example: `lask run show-version` resolves the top-level function `show_version`, and `--out-dir dist` binds to the parameter `out_dir`.
- Matching is performed with the name after replacement; if there is no match, it is an undefined reference error.
- Since identifiers cannot contain `-` (3.2), this mapping never maps multiple candidates to the same name, and resolution is always unique.
- camelCase names (`buildAndTest` etc.) are not subject to the mapping and are specified with their names as is.

Function path:

- A function in a namespace the entry module re-exports (Chapter 5, "Namespace re-export") is named by its **function path**: its namespaces and its name, given as separate words, as words joined by `.`, or both. For `export * as db from "./db.lask"`, `lask run db migrate` and `lask run db.migrate` both call `migrate` of `db.lask`; through a namespace `tools` of `db`, `db tools run-it`, `db.tools run-it`, `db tools.run-it` and `db.tools.run-it` all name `run_it`.
- The path is read from the first word after the `lask` options: each word after it belongs to the path while what has been read names a namespace, and the first word that does not complete a namespace is the path's last word. A word beginning with `-` is never part of the path. The mapping above applies to each name in it.
- The reading is unambiguous. A namespace cannot share its name with a declaration or another name of its module (Chapter 5), so a name is either a namespace, after which the path goes on, or not, and the path ends at it. A namespace takes no arguments, so the word after one is never one of them; past the path's last word, every word is an argument, even one that spells a name of a namespace.
- A path that ends at a namespace names a group of functions, not a function: `lask run db` is a usage error (`E-CLI-USAGE`) whose message lists the names that may follow it. `lask run db --help` lists the functions of the namespace (11.6).
- The same holds wherever a subcommand takes a function name: `run`, `eval`, their `--help` (11.6), `envs` (11.4) and `secrets` (11.10). For `envs` and `secrets`, which take nothing after the function, a word after the path is a usage error.
- Where the CLI writes the path for a person to read or type, it writes it as words (11.6). JSON output, the keys of `confirm` in the project file (Chapter 5), the default phrase of a confirmation, and logs keep the qualified name as declared, `db.migrate`, since they name the declaration.

Keyword argument forms:

- A keyword argument for parameter `p` is given as `--p <value>` or `--p=<value>`.
- If the parameter name is a single character, the short form `-p <value>` may also be used. Since no identifier begins with a digit (3.2), a token such as `-1` is never a short form: it is a positional argument (a negative number under `auto` or `json` decoding).
- Example: for `retry(cmd: String, --n: Number = 3)`, `lask run retry "make test" -n 5` corresponds to the function call `retry("make test", n = 5)`.

Flags:

- A keyword parameter of type `Bool` or `Bool | Null` is a **flag**. Written without a value (`--dry-run`, or `-v` for a single-character name), it binds `true`, whatever the decoding mode.
- A flag takes the token after it as its value only when that token is exactly `true` or `false`, so `--dry-run true` and `--dry-run false` keep their meaning. Any other token after a flag is read as if the flag were not there: `lask run tag --all v1` binds `all = true` and the positional argument `v1`.
- `--flag=<value>` gives the value in the token itself, as for any keyword argument, and is the form to use for `null`.
- A positional argument that is the text `true` or `false` cannot directly follow a flag; it is written before the flag, or after `--`.

Binding rules:

1. Resolve the target module (`--module`, default `main.lask`) and obtain the function specified by the first positional argument, among the public symbols of that module: those it declares, and those it re-exports under the name it publishes them by (Chapter 5). A re-exported function is invoked as the declaration it names, with its parameter list intact. A declaration marked `internal` is not reachable.
   The command line calls functions: a public symbol whose type is a function type, which is a function declaration or a value binding whose value is a function (`inc = \(x: Number) -> x + 1`). A plain value binding (`version = "1.0"`) is not called, and naming one is a usage error (`E-CLI-USAGE`) that says so; a value the command line is to print is written as a function of no parameters (`version() = "1.0"`). An `internal` declaration of the entry module (Chapter 5) is not called either, and the usage error says it is internal rather than that there is no such function; so does one of a module a namespace refers to, named by its function path (below), and the error names that module. The same holds wherever a subcommand takes a function name: `run`, `eval`, their `--help` (11.6), `envs` (11.4) and `secrets` (11.10).
2. Bind the positional arguments after the function name, from left to right, to the positional parameters in declaration order. Positional arguments exceeding the number of positional parameters are collected into the variadic parameter (variadic collection in 7.5).
3. Bind keyword arguments to parameters with matching names. Unknown names and duplicate bindings are pre-execution errors (corresponding to `E-TYPE-KEYWORD` in 7.5).
4. Keyword parameters that were not bound are completed with the default values from the function definition (default-value completion in 7.5). A required keyword parameter (6.1) that was not bound is a pre-execution error (`missing keyword argument: '--target'`).
5. If the number of positional arguments does not match the number of positional parameters (excluding collection by a variadic parameter), it is a pre-execution error.

Argument decoding modes:

- `--arg-decode text`: treats all arguments as `String`.
- `--arg-decode json`: interprets each argument as a JSON value.
- `--arg-decode auto`: JSON if interpretable as JSON, otherwise `String`.
- The default when unspecified is `auto`.
- Decoding applies to the values of both positional and keyword arguments.
- JSON with a number beyond the range of `Number` (4.1), such as `1e400`, or with an object that has a key more than once (13.1), is `E-CLI-USAGE` under `json` and under `auto` alike: it is JSON, and `auto` does not take it as the `String` it is spelled as.

Type conformance rules:

- After binding, each argument must satisfy the call conformance of 7.5.
- In `auto` mode, when ambiguous, `String` takes precedence.
- A parameter whose type is a union is bound when the decoded value conforms to one of its members (4.4); no member is preferred over another, and the decoding mode alone decides what the token becomes. So for a parameter of type `Number | Null`, `--n 8080` binds a `Number` and `--n null` binds `Null` under `auto` or `json`, while under `text` both are `String` and neither conforms.
- Decoding failure or type mismatch must be reported as an error before function evaluation begins.
- An argument given for a parameter whose type is refined (4.7) is checked against its contract once it is decoded, before anything runs: before the access check, the confirmation and the reading of stdin. One that breaks it is a usage error (`E-CLI-USAGE`) naming the argument, its value and the predicate. A predicate that reads a parameter the command line leaves to its default is checked at the call instead (8.3). `cmd` decodes no argument (11.8), so nothing of this applies to it.
- A function that declares type parameters (4.2), or whose parameters' inferred types have them (4.3), is invoked with each type parameter instantiated as follows, and its arguments are decoded and checked against the resulting types.
  - An unbounded one is instantiated at `Any`. This is sound because it is opaque within the body (4.4): whatever the CLI hands over, the body can only pass it along.
  - One with a type bound `B` is instantiated at `B`, the widest type it admits.
  - One with a named bound is decoded at `Any`, then instantiated from the types of the decoded values, as a call instantiates it from the types of its arguments (4.4). Each value in a position of the parameter's type contributes the type a literal of it would have (4.3). The values must agree on one type, and that type must satisfy the bound; otherwise it is a usage error (`E-CLI-USAGE`) before evaluation begins. A body may compare, sort or interpolate such a value, so it cannot be handed one outside its bound. A map keyed by such a parameter is decoded with `String` keys, since the keys of a JSON object are text, so a parameter `m: Map<K, T>` instantiates `K` at `String`; a parameter that wants number keys is annotated `Map<Number, T>`, whose keys are read by the rule of 15.8.
  - One with a class bound (4.6), `orderable` included, is decoded and instantiated in the same way, and the type the values agree on must be one with an instance of the class: for `orderable`, `Number`, `String` or a type with an instance declared. The instance it selects is the one the function runs with, so the values must give a type: when they give none, as an empty array gives none for its elements, it is a usage error (`E-CLI-USAGE`) as well. A JSON object gives a record type, so `--arg-decode json` can select the instance for a record type such as `Version` (4.6). A parametric instance gives types without end, and the CLI selects among those it gives with a type the program has an instance for, or `Number`, `String` or `Bool`, put in for each of its type parameters: `Array<Version>` and `Array<Number>`, but not `Array<Array<Number>>`, for the instance above. Another type is a usage error (`E-CLI-USAGE`).
  - One that a parameter written without an annotation gave rise to (4.3), with a named bound that admits `String`, is instantiated at `String`, and its values are taken as the text written. A body that does no more with a value than interpolate or compare it does not say it wants a number, so `--version 1.0` stays `"1.0"` and is not read as the number `1`. Annotating the parameter, or writing the type parameter, chooses another decoding.
- Functions with positional parameters of type `Environment` or `Runnable` are excluded from direct CLI invocation (since no decoding mode can construct such a value, this is a pre-execution error). Keyword parameters of these types are completed with their default values, but values cannot be supplied from the CLI. To select the environment externally, receive a `String` etc. and choose inside the function among environments written there (`case (target) { "amd64" -> #alpine:3.20(platform = "linux/amd64") ... }`); every image stays written as a head (6.7). A run option may be taken from such a value directly, and given to `runnable` (15.5).

Confirmation:

- When the project file asks for confirmation before the function the CLI calls (Chapter 5), the CLI obtains it after the arguments are bound and before anything is evaluated or stdin is read. A refused confirmation therefore leaves nothing done.
- Only the called function's entry is consulted. Functions it calls are not asked about: a prompt in the middle of a run would come after earlier steps had taken effect.
- A `when` condition is judged on the bound arguments. A keyword parameter the command line leaves out has its default when that default is a literal. Any other default is known only once the run has started, so a condition on it is taken to hold.
- When stdin and stderr are both terminals, the CLI writes to stderr the function, the arguments that matched `when`, and the phrase, and reads one line from stdin. The run proceeds only if the line, with surrounding white space removed, equals the phrase.
- `--confirm`, a `lask` option placed before the function name, approves the confirmation without asking. It takes no value.
- Without a terminal and without `--confirm`, the run is refused.
- The environment variable `LASK_CONFIRM` may be set to `tty`, where runs without a terminal (an agent's, for instance) must not confirm: `--confirm` is then a usage error (`E-CLI-USAGE`), and only a typed confirmation counts. Any other non-empty value is a usage error.
- A refused confirmation is `E-CLI-NOT-CONFIRMED`, with exit code `4`. Its message names the function and the expected phrase.

Difference between `run` and `eval`:

- The only difference between `run` and `eval` is the handling of the evaluation result. `eval` outputs the evaluation result to stdout, and `run` does not (11.3).
- The semantics of binding, evaluation, failure propagation, and exit codes are identical for both.
- `eval` is intended for passing return values via shell pipes to other commands or another `lask` invocation, composing tasks ad hoc. For one-off task execution, the output of return values is noise, so `run` is normally used.

### 11.3 Input/Output Contract

The CLI's input/output follows the contract of Chapter 9 and must satisfy the following.

Standard input contract:

- stdin is always read as a UTF-8 string and bound to `stdin` as a `String` value (9.2–9.4). No option to select a decoding mode (`--stdin-decode` etc.) is provided.
- Structuring such as line splitting or JSON interpretation is performed inside the function by applying `split` / `from_json` etc.
- `run` / `eval` accept stdin.
- `repl` uses stdin for interactive input, and therefore does not provide the `stdin` reference variable to what is typed at the prompt (9.2, 9.3, 11.9).
- `check` / `lsp serve` may accept stdin, but the meaning must be defined in the subcommand specification.
- `cmd` connects stdin to the invoked program rather than binding it as a value (11.8). It evaluates no function, so the `stdin` reference variable of 9.3 does not arise.

Standard output contract:

- What is written to stdout is written in the format `--output` gives (11.1): `text`, `json` or `pretty-json`, `json` by default for the evaluation result of `eval` and `text` for everything else.
- `text` is human-readable display, `json` is machine-readable display, and `pretty-json` is formatted JSON display.
- `eval` outputs the evaluation result to stdout in that format.
- `run` does not output the evaluation result to stdout. `run` must not output anything to stdout.
- `cmd` produces no evaluation result. Its stdout is the invoked program's stdout, passed through unchanged and never relayed (11.8), so the rule for evaluation results does not apply to it and the output of `lask cmd` can be piped.
- The one exception is help display (11.6). When `--help` is given, no function is evaluated, so the contract for evaluation results does not apply and `run` writes the help to stdout.
- `check` outputs diagnostic results to stdout.
- For both `run` / `eval`, the output destination for execution logs and diagnostics is stderr (9.6, Chapter 12).

Standard error contract:

- stderr is the output destination for logs (9.6). During execution of `run` / `eval`, the command execution log (12.3) is output to stderr in real time.
- On execution failure, the error code, a summary, and, as necessary, position information are output to stderr.
- When `--log-format json` is specified, stderr output uses JSON Lines as the canonical form (12.2).
- Secrets must not be output in plaintext to stderr.

Exit code contract:

- `0`: success
- Uncaught failure: the `code` of the `Error` value (8.10). Command failure passes through that command's exit code; other runtime errors default to `2`; external I/O errors (including image materialization failure and environment resolution failure) default to `3`; `fail` passes through the specified value. If `code` is not an integer in 1–255, it is normalized to `1`.
- `1`: syntax or static validation error (detected before evaluation; no `Error` value is generated)
- `4`: CLI usage error (invalid option, missing argument, etc.), including a refused confirmation (`E-CLI-NOT-CONFIRMED`, 11.2)
- `128 + n`: a `run` or `eval` stopped by the signal `n` (`E-RUNTIME-INTERRUPTED`, 11.12): `130` for SIGINT, `143` for SIGTERM

Overlap of exit codes:

- If a command fails with exit code `1` or `4`, it cannot be distinguished from a syntax error or CLI usage error by the process exit code alone. Exit codes are primary information for recovery and script integration; accurate discrimination of the kind is performed with the machine-readable diagnostics on stderr (error codes; Chapter 14).

Representative examples:

```text
# Type check only (main.lask is the default target)
lask check

# Function execution (local; JSON is interpreted via from_json(stdin) inside main.lask)
echo '{"name":"alice"}' | lask run greet

# Execution with keyword arguments (in main.lask: greet(name: String, --prefix: String = "hello"))
lask run greet alice --prefix hi

# Variadic arguments (in main.lask: sum(...xs: Array<Number>))
lask run sum 1 2 3

# Execution on a fixed image (in ci.lask: build() = $[#alpine:3.20] ...)
lask run --module ci.lask build

# Execution in a container built from a recipe (in ops.lask:
# provision() = $[#./infra/Dockerfile] ...)
lask run --module ops.lask provision

# The environments provision uses, and whether each image is present
lask envs list provision
```

### 11.4 Environment List (`envs`)

`envs list` enumerates the execution environments used by tasks and reports, for each, what the lock file resolves it to, what requires it, and whether its image is on the container engine.

Syntax:

```text
lask envs list [--module <path>] [<function>]
```

Enumeration rules:

- If no function is specified, the environments reachable from the module are enumerated (static scan of environment heads, 6.7): those in its declarations, keyword parameter defaults included, in the declarations it re-exports, by name or through a namespace (Chapter 5), and in the environment of every command word the module has, declared or imported, through every declaration they reference in any module (Chapter 5). A declaration of an imported module that nothing reachable references is not scanned; one the module re-exports is reachable, since the command line calls it (11.2).
- If `<function>` is specified, the enumeration is limited to the environments used on the call graph reachable from that function. It names a function the command line can call, as `run` takes it, by the function-name mapping and the function path of 11.2.
- Reachability is an over-approximation. A superset of the environments that may be used must be reported; under-reporting is not permitted. Functions passed around as function values are included conservatively.
- What is enumerated is the heads: every image is named by one (6.7), so every environment is enumerated concretely. Run options change no image, and add no entry.

Columns:

- `ENVIRONMENT`: the head, in the notation of 6.7 (`#local`, `#alpine:3.20`, `#./infra/Dockerfile`). A registry reference used with a `platform` lists the platforms it is used with, `native` for the daemon's own. The content-hash directory of a cached dependency in a path is shown as `…`.
- `KIND`: `local`, `registry` or `recipe`.
- `PINNED`: what the lock resolves it to: the digest of a registry reference, or the content-addressed tag of the image a recipe builds (10.3), shown to its first twelve hexadecimal digits (`sha256:be7c8de0160a`, `lask/b61fd44bd7eb`). `—` when there is nothing to resolve or the lock does not pin it yet.
- `REQUIRED BY`: where each head naming it is written: the module — a file of the project by its path, a dependency by its name — and the declaration, or the command word of the entry module whose environment it is; `(default --<name>)` when the head is the default of a keyword parameter (10.3). A head that dispatch copies into a command string (10.9) is shown where it is written. Two are shown, and how many more.
- `STATUS`: `ok` for `local`; for a `container` environment `present`, `missing (lask sync)`, `not pinned (lask sync)`, or `?` when the daemon cannot be reached.

Rules:

- The container engine is asked once whether it can be reached, and then whether each pinned image is present. Nothing is pulled or built, and no command runs in any environment.
- When the daemon cannot be reached, a warning on stderr says so and why, and every `container` status is `?`.
- `envs list` reports; it does not fail. A missing or unpinned image, or a daemon that cannot be reached, is a status, and the exit code is `0`.
- After the table, one line counts the environments by kind and by status.

Output and exit codes:

- The table is on stdout. With `--output json` it is an array with one object per environment: `environment`, `kind`, `pinned` (in full, or `null`), `required_by` (every place, in full) and `status`.
- Exit codes: `0` when the environments were listed; `1` for static errors (invalid module, invalid lock file); `4` for CLI usage errors (nonexistent function name, etc.) (following the classification in 11.3).

Execution example:

```text
$ lask envs list
ENVIRONMENT                  KIND      PINNED               REQUIRED BY                         STATUS
#local                       local     —                    main.lask: deploy                   ok
#golang:1.22                 registry  sha256:6f3c8a1e09bd  main.lask: build                    present
#node:24.21.0-alpine3.24     registry  sha256:ebfe2f904627  tools: node (default --image)       missing (lask sync)
#./infra/Dockerfile          recipe    lask/71bc04d9e2aa    main.lask: provision                present

4 environments (1 local, 2 registry, 1 recipe): 1 ok, 2 present, 1 missing; 3 pinned in lask.lock.json
```

`envs commands` enumerates the command executions reachable from the module and reports, for each execution environment, the programs they run.

Syntax:

```text
lask envs commands [--module <path>] [--verbose] [<function>]
```

Enumeration rules:

- What is enumerated is every command execution expression (6.6), and every call of `run` (15.5), in the declarations reachable by the rules of `envs list`; with `<function>`, on the call graph reachable from that function. Reachability over-approximates in the same way.
- A command word declared on an environment (Chapter 5) that no reachable command runs is not enumerated: it is listed by `lask cmd --help` (11.8). Nor are the built-in functions that take an environment without running a command (15.11).
- Nothing is evaluated, no command runs, and the container engine is not contacted.

Environment rules:

- The environments a command may run in are determined statically from its environment expression — for a command whose environment dispatch selected (10.9), the environment of the command declaration that supplied it — and over-approximate, as enumeration does.
- Every head the expression reaches is an environment the command may run in: a head written in it; what the expression of a top-level value binding it references reaches; and every head reachable from a function it references. An entry of a top-level map or record named by a literal key reaches only what that entry does, and a call of a top-level function does not reach the default of a keyword parameter the call supplies.
- A parameter whose type can hold an environment — `Environment`, `Runnable`, `Any`, or a type containing one of them — makes a command whose environment expression can take its value **dynamic**: what a caller passes is not enumerated. A local binding takes what its expression reaches. The default of a keyword parameter is still reached, and its head is listed.
- A dynamic command is listed under `(dynamic)` in addition to the heads it reaches.
- The session a `with_container` body receives as its parameter (15.5) reaches what the call's first argument reaches, so a command run with it is listed under the environment the session is opened on.

Program rules:

- The programs of a command are read from its command string as written, before interpolation, by the segmentation of 10.9: the command word of each segment, nested regions included, in order of occurrence.
- Unlike dispatch, every command word is a program, candidate or not. A path is shown as written (`tools/report.sh`), and so is a word containing a hole (`#{bin}/lask`).
- A shell reserved word in command position is not a program. When the command word is `!`, `{`, `}`, `if`, `then`, `elif`, `else`, `fi`, `while`, `until`, `do`, `done` or `esac`, it is skipped, together with the assignment words after it, and the next word is the command word; a redirection in command position (`> out`, `2>&1`) is skipped in the same way, with its target; a segment whose command word is `for`, `case`, `select` or `in` contributes nothing. These rules apply only to this listing, and change nothing in dispatch, which gives no meaning to a reserved word, nor to a redirection in command position.
- A command string that cannot be segmented has the one program `(unanalysable)`. A command line passed to `run` is a value, not written text, and has the one program `(computed)`.

Columns:

- `ENVIRONMENT`: the head, in the notation of `envs list`, or `(dynamic)`. Environments are listed `#local` first, then registry references and recipes in order of their notation, then `(dynamic)`.
- `PROGRAM`: one row for each program run in the environment, in order of its text.
- `USED BY`: the declarations whose commands run it, in the notation of `envs list`, two shown and how many more. A declaration whose command may run in more than one environment, or is dynamic, is followed by its environment expression as written in parentheses (`main.lask: test (envs[env])`).

Rules (`--verbose`):

- With `--verbose`, each environment is followed by one line for each command that may run in it: where it is written (`<module>:<line>`), the declaration it is in, the command string as written, with its continuation lines joined, and, when it is not the head of the environment it is listed under, its environment expression as written, or `command "<word>"` for a command whose environment dispatch selected.

Output and exit codes:

- The table is on stdout, followed by one line counting the environments, the programs and the commands.
- With `--output json` the output is the same whether or not `--verbose` is given: an array with one object per environment: `environment`, `kind` (`local`, `registry`, `recipe` or `dynamic`), `programs` (an array of `program` and `used_by`, every place in full) and `commands` (an array of `command`, `programs`, `module`, `line`, `declaration` and `via`, the environment expression, `null` when it is the head of the environment).
- Exit codes: as for `envs list`.

Execution example:

```text
$ lask envs commands
ENVIRONMENT               PROGRAM  USED BY
#local                    rm       main.lask: clean
#alpine:3.20              make     main.lask: pick (envs[env])
#debian:13                make     main.lask: pick (envs[env])
#golang:1.22              go       main.lask: build, main.lask: test
#node:24.21.0-alpine3.24  cd       main.lask: test_web
#node:24.21.0-alpine3.24  npm      main.lask: test_web
(dynamic)                 cat      main.lask: show

5 environments and (dynamic): 6 programs in 6 commands

$ lask envs commands --verbose pick
#alpine:3.20
  main.lask:9  pick  make  ← envs[env]
#debian:13
  main.lask:9  pick  make  ← envs[env]

2 environments: 1 program in 1 command
```

`envs files`, `envs network` and `envs access` enumerate the uses of environments reachable from the module and report what each may reach past its container: the host files, the networks, or both (10.7, 10.11).

Syntax:

```text
lask envs files [--module <path>] [--verbose] [<function>]
lask envs network [--module <path>] [<function>]
lask envs access [--module <path>] [<function>]
```

Enumeration rules:

- What is enumerated is every use of an environment (10.11) in the declarations reachable by the rules of `envs list`; with `<function>`, on the call graph reachable from that function. Reachability over-approximates in the same way.
- Environments and options are resolved as 10.11 resolves them, parameters included: a parametric use is resolved at each call on the enumerated call graph. A function enumerated from, being one the command line may invoke, resolves its own parameters as an invocation would: a parameter of type `Environment` or `Runnable` from its default, since none can be given there (11.2), and is `(dynamic)` without one; any other parameter may be given, so an option it supplies is `(computed)`. A use whose environment is unresolved is listed under `(dynamic)`; an option that is not static is shown as `(computed)`.
- Uses are grouped into rows by the head of their environment together with the values of the run options the listing shows: `base_mount`, `base_access`, `volumes`, `read_only` and `tmpfs` for `envs files`; `network`, `egress`, `publish`, `dns`, `dns_search` and `add_hosts` for `envs network`; and `base_access`, `volumes`, `network`, `egress` and `publish`, those that enter the access set, for `envs access`. Two uses of one head that differ in one of these options are two rows; uses that differ only in other options are one.
- Nothing is evaluated, no command runs, and the container engine is not contacted.

Common columns:

- `ENVIRONMENT`: the head, in the notation of `envs list`, followed in braces by the names of the options the listing shows that are given (`#node:24.21.0-alpine3.24{base_access,network}`), or `(dynamic)`. Rows are ordered as `envs commands` orders environments.
- `CHECK`: what the constraints covering the uses of the row (10.11) find: `ok`, `exceeded` or `unproven`, the worst of them when they differ, or `—` when no use of the row is covered by one. A use left to a parameter of the function enumerated from is `—`: each call of it, and its invocation, is where it is checked. A use covered by `runs: false` is `exceeded` whatever its environment is.
- The listings are made whether or not the program keeps to its constraints: they are where what a constraint finds is seen whole.
- `REQUIRED BY`: the declarations whose uses are in the row, in the notation of `envs list`, two shown and how many more. A parametric use resolved at a call is shown as the declaration of the call, `→`, and the declaration the use is written in (`main.lask: ok → release_of`), unless the call is in the declaration the use is written in.
- An entry that reaches past what the base directory alone gives is marked `!`: the host for `#local`, a volume, a `default` or `host` network, and a published port. A volume that gives what the host has (10.11) is marked `! (host)`. An `egress` network is not marked: it reaches only the destinations it lists, which are shown.

Columns (`envs files`):

- One line for each mount of the row, after the row's first: the base directory, by each key of its `files` table, then each volume, then the root filesystem of the image and each `tmpfs`, which hold nothing of the host and are shown for what a command may write.
- `TARGET`: where the mount is in the container (`/work`, `/work/dist`, `/var/run/docker.sock`); `/` for `#local`.
- `SOURCE`: the path relative to the base directory for a mount of it; for a volume, its host path, normalized, and written with a leading `./` when it is relative to the base directory and stays inside it, or `volume:<name>`; `(image)`, `(tmpfs)`, or `(host)` for `#local`.
- `ACCESS`: `rw`, `ro` or `none`.
- With `--verbose`, each row is followed by one line for each call of a filesystem function (15.11) among its uses whose path is a string literal: where it is written, the declaration, the function and the path.

Columns (`envs network`):

- `NETWORK`: `none`, `egress` when `egress` is given, `default`, `<name> (default)` for a named network, `host`, or `host (unbounded)` for `#local`.
- `EGRESS`: the entries of `egress`, `(none)` for an empty one, or `—` when it is not given.
- `INBOUND`: the entries of `publish`, or `—`.
- `NAME RESOLUTION`: the entries of `dns`, `dns_search` and `add_hosts`, or `default`.

Columns (`envs access`):

- `FILES`: the `files` table of the row in one line (`. ro, dist rw, .env none`), followed by the number of volumes when there are any; `host (unbounded)` for `#local`.
- `NETWORK`: as for `envs network`, followed by `+ inbound` when `publish` has an entry.
- With `<function>`, the table is preceded by one line giving the constraints the function is checked against (10.11), its module's and then its own, as they are written, each by its fields or its name, the terms of a conjunction joined by `&` (`within Offline & { files: "ro" }`), and the two joined by `and`; or `within: none`.

Output and exit codes:

- The table is on stdout, followed by one line counting the rows by kind and by `CHECK`, where `—` is counted as `unconstrained`.
- With `--output json` each is an array with one object per row: `environment`, `kind` (`local`, `registry`, `recipe` or `dynamic`), `check` (`null` for `—`), `required_by` (every place, in full), and `files`, `network`, or both for `envs access`:
  - `files`: an array with one object per line of `envs files`, `target`, `source` and `access`, without the `!` mark.
  - `network`: `class` (`none`, `egress`, `default`, `host`, `computed`, or `dynamic`), `name` (the value of `network`, or `null`), `egress` (the entries of `egress`, or `null` when it is not given), `inbound` (the entries of `publish`) and `name_resolution` (the entries of the `NAME RESOLUTION` column).
  - `reads`, for `envs files --verbose`: an array of `function`, `path` and `declaration`, the calls of filesystem functions with a literal path.
  - A value shown as `(computed)` is `null`, and so are `inbound` and `name_resolution` for `(dynamic)`.
- `envs files`, `envs network` and `envs access` report; they do not fail. A use that exceeds its constraint or cannot be shown to stay within it is a `CHECK`, and the exit code is `0`; `check` (11.3) is what fails on it. Otherwise, exit codes are as for `envs list`.

Execution example:

```text
$ lask envs files build
ENVIRONMENT                            TARGET       SOURCE    ACCESS  CHECK  REQUIRED BY
#node:24.21.0-alpine3.24{base_access}  /work        .         ro      ok     main.lask: build
                                       /work/dist   dist      rw
                                       /            (image)   rw

1 row (1 registry): 1 ok

$ lask envs network
ENVIRONMENT                        NETWORK             EGRESS                  INBOUND    NAME RESOLUTION  CHECK     REQUIRED BY
#local                             host (unbounded) !  —                       —          default          —         main.lask: deploy
#alpine:3.22.2                     default !           —                       —          default          exceeded  main.lask: bad → release_of
#alpine:3.22.2{network}            none                —                       —          default          ok        main.lask: ok → release_of
#node:24.21.0-alpine3.24{egress}   egress              registry.npmjs.org:443  —          default          —         main.lask: fetch
#nginx:1.27{publish}               default !           —                       8080:80 !  default          —         main.lask: serve
(dynamic)                          (unknown)           (unknown)               (unknown)  (unknown)        —         main.lask: release_of

6 rows (1 local, 4 registry, 1 dynamic): 1 ok, 1 exceeded, 4 unconstrained

$ lask envs access build
within { volumes: false, outbound: false } and within { files: { ".": "ro", "dist": "rw" } }
ENVIRONMENT                                    FILES          NETWORK  CHECK  REQUIRED BY
#node:24.21.0-alpine3.24{base_access,network}  . ro, dist rw  none     ok     main.lask: build

1 row (1 registry): 1 ok
```

`envs secrets` enumerates where the secrets of the program are given (10.11): which secret reaches which environment, and by which channel.

Syntax:

```text
lask envs secrets [--module <path>] [<function>]
```

Enumeration rules:

- Uses are enumerated, and what reaches them resolved, as for `envs access`, on the same call graph. A parameter of the function enumerated from carries nothing unless it is `!!`-marked, as at an invocation.
- There is one row for each secret, channel and environment, in the notation of `envs access`; a use that no secret reaches is not listed. A use whose `secrets` component is unresolved is listed under the secret `(unknown)`.
- Rows are ordered by secret, as they are written in the program, and then as `envs access` orders environments.
- Nothing is evaluated, and no secret reference is resolved: a secret is shown by where it originates, never by a value.

Columns:

- `SECRET`: where the secret originates, as 10.11 names it, or `(unknown)`.
- `CHANNEL`: `env <NAME>`, `option <name>`, `command` or `file`. `option`, `command` and `file` are marked `!`.
- `ENVIRONMENT`: the head, followed in braces by the names of the options of the row that carry the secret (`#amazon/aws-cli:2.31.9{env}`), or `(dynamic)`.
- `CHECK` and `REQUIRED BY`: as for `envs access`, where `CHECK` is what the constraints covering the uses find of their `secrets` component.
- `NETWORK`: as for `envs network`, marked `!` when it is `default` or `host`: the secret is in a container that may send it anywhere. A container given `egress` may send it only where its entries name, and is shown with them (`egress: api.example.com:443`).
- With `<function>`, the table is preceded by one line giving the constraint the function is checked against, or none.

Output and exit codes:

- The table is on stdout, followed by one line counting the rows by `CHECK`, as for `envs access`.
- With `--output json`, an array with one object per row: `secret` (`module`, `declaration`, `name` and `kind` — `value`, `parameter`, `binding` or `mark_secret` — and `location`; `null` for `(unknown)`), `channel` (`kind`: `env`, `option`, `command` or `file`, and `name`, `null` for `command`, `file`, and a variable of `env` whose name is not static), `environment`, `kind`, `network` (as for `envs network`), `check` and `required_by`.
- It reports, and does not fail, as `envs access` does.

Execution example:

```text
$ lask envs secrets
SECRET                    CHANNEL                    ENVIRONMENT                 NETWORK    CHECK     REQUIRED BY
main.lask: whoami --key   env AWS_SECRET_ACCESS_KEY  #amazon/aws-cli:2.31.9{env}  default !  ok        main.lask: whoami
main.lask: leak --key     command !                  #alpine:3.22.2              default !  exceeded  main.lask: leak

2 rows: 1 ok, 1 exceeded
```

### 11.5 Dependency Management (`deps`)

`deps` lists, graphs, edits and removes the external dependencies declared in the project file (Chapter 5). Fetching the declared dependencies and writing the lock file is `sync` (11.7).

Syntax:

```text
lask deps list [--module <path>]
lask deps graph [--module <path>] [<name>] [--depth <n>]
lask deps add <name> (--git <url> [--rev <rev>] | --url <url>) [--module <path>]
lask deps rm <name> [--module <path>]
```

Which dependencies are used:

- A direct dependency is **used** when a `.lask` file of the project imports it: `import ... from "<name>"` (named or as a namespace, a deep import included), `import command { ... } from "<name>"`, or a re-export from it (Chapter 5).
- Every `.lask` file under the project directory counts, not only the modules the entry module reaches, so that a module run with `--module` keeps what it imports. Hidden directories (the module cache among them), `node_modules`, and a subdirectory with a `lask.json` of its own (another project) are not searched. A file that does not parse is searched for `from "<name>"` as text.
- A transitive dependency is used when the dependency that declares it is.

Rules (`list`):

- `list` reports every dependency, direct and transitive (by its lock path, `parent>child`), with what declares it, what the lock records, and one status. It reads the project file, the lock file, and the cache; it reaches no network.
- Columns: `NAME`, `SOURCE` (`git <repository>` or `url <url>`), `REQUESTED` (what the declaring project file requests), `LOCKED` (what the lock records as requested), `REV` (the pinned commit, to seven digits), `HASH` (the content hash, to twelve), `STATUS`.
- The status is the first of the following that holds:
  - `not locked (lask sync)`: declared, with no lock entry.
  - `not in lask.json (lask sync drops it)` (`not declared by its parent` for a transitive one): a lock entry nothing declares.
  - `unknown: its parent is not cached (lask sync)`: a transitive dependency whose parent's tree, which declares it, is not in the cache.
  - `stale: <reason> (lask sync)`: the lock entry disagrees with the declaration: another repository or URL, or another requested reference (`locked v0.3.0, declared v0.4.0`). This is exactly the disagreement for which reading the program is `E-MODULE-LOCK-STALE` (Chapter 5), and for which `sync` pins the entry afresh. Nothing else makes an entry stale: a newer revision upstream is not known without the network, and a tag moved upstream is found by `sync` (`E-IO-MODULE-REV-MOVED`).
  - `unused (lask sync --prune)`: a direct dependency no `.lask` file of the project imports.
  - `not cached (lask sync)`: the cache does not hold the content the lock pins.
  - `ok`.
- `list` reports; it does not fail on a status. After the table, one line counts the dependencies, direct and transitive, and their statuses.

Rules (`graph`):

- `graph` shows the dependency graph the lock file records, as a tree from the entry module, each dependency with its source, requested reference and pinned commit.
- With `<name>`, only the paths that reach a dependency of that name are shown, and it is marked. A name the lock does not hold is a usage error.
- With `--depth <n>`, only `n` levels below the entry module are shown.

Rules (`add`):

- `add` resolves the specified source, computes its content hash, verifies the policy, records the entry under `<name>` in `lask.json` (creating the file if it does not exist), records the resolution in `lask.lock.json`, and places the verified source in the cache.
- `<name>` must conform to `lower_id` (3.2). If an entry with the same name already exists, it is replaced.
- Before recording, `add` presents the images the dependency uses. In an interactive session it requires confirmation.
- The recorded hash follows the trust-on-first-use model: the content trusted at recording time is pinned, and any subsequent change to the published source is detected by `sync` (11.7).
- `--git` accepts `--rev` (a tag or a full commit SHA). When it is omitted, `add` lists the repository's tags and takes the latest release tag: a tag of the form `MAJOR.MINOR.PATCH` in decimal, optionally prefixed with `v`, the highest by numeric comparison of its three parts. A pre-release (`v2.0.0-rc1`) or any other tag is not a release tag. The tag chosen is written to stderr and recorded as `rev`, so the entry names a tag, as one written by hand does, and is pinned like any other. A repository with no release tag is a failure, and the message asks for `--rev`.
- `--url` accepts an archive or a single `.lask` file (Chapter 5).

Rules (`rm`):

- `rm` removes a direct dependency: its entry in `lask.json`, its lock entry and those of the dependencies under it, the cache entries no remaining lock entry uses, and the lock entries of the images the program no longer requires (10.3; the program is read again to find them). It reaches no network.
- A dependency a `.lask` file of the project still imports is not removed: the imports are listed, and it is a usage error. A transitive dependency is not removed either: the dependency that declares it is named.
- Images on the container engine are not removed, since the engine may serve other projects; the ones no longer required are named.
- The cache is cleaned only when it is the project's own (`.lask/deps`), not one `LASK_CACHE_DIR` names, which other projects may share.

Output and exit codes:

- `list` and `graph` write a table and a tree to stdout; with `--output json`, an array and a nested object.
- `0`: the operation completed successfully.
- `1`: the project file or the lock file is malformed or violates the schema (Chapter 5); or a policy violation was detected before fetching.
- `3`: a fetch or verification failure in `add` (network failure, `E-IO-MODULE-HASH-MISMATCH`, `E-IO-MODULE-REV-MOVED`), or a repository without `--rev` whose tags cannot be listed or include no release tag.
- `4`: CLI usage error, including `rm` of a dependency still imported or not declared, and `graph` of a name the lock does not hold.

### 11.6 Help Display (`--help`)

`--help` displays the usage of the functions defined in a module. Its purpose is to make the tasks a repository provides discoverable without reading the module source.

Syntax:

```text
lask run  [--module <path>] [lask options ...] <function> --help
lask eval [--module <path>] [lask options ...] <function> --help
lask run  [--module <path>] [lask options ...] --help
lask eval [--module <path>] [lask options ...] --help
lask run  [--module <path>] [lask options ...] <namespace> --help
lask eval [--module <path>] [lask options ...] <namespace> --help
```

- Only `run` and `eval` provide function help. As in 11.2, the two are identical in this respect.
- When a function name is given, the help of that function is displayed. When it is omitted, the CLI option help is displayed, followed by the list of callable functions in the target module. When the function path (11.2) ends at a namespace, the list of the functions it holds, through any number of namespaces, is displayed, headed `Functions in db:`; its JSON form is the function list.
- Function-name mapping follows 11.2, so `lask run show-version --help` displays the help of `show_version`.
- A function that declares type parameters (4.2) is displayed with them and their bounds, as `first<T>` or `largest<T: orderable>`, where its declaration is being described: the heading of its help, the list of a module's functions, and an editor hover. Where the name is instead something to type — the usage line, a completion candidate, the function argument of `lask run` — it appears plain, since the type parameters are not written at a use site (4.2). A function *value* carries no type parameters, having been instantiated at the reference position (4.4), so `FunctionRef` (13.2) never shows one.
- The interception rules for `--help` (standalone token, `-h`, `--`, `--help=<value>`) are defined in 11.2.
- If the function declares a keyword parameter named `help`, `--help` still displays the help. That parameter can be supplied only as `--help=<value>`. The advisory diagnostic `W-CLI-PARAM-SHADOWED` (14.2) is reported for it.
- Help display takes precedence over argument binding. Binding errors (11.2) are not reported when `--help` is present: `lask run build --out_dir 1 --help` displays the help and exits `0`.

Sources of help information:

- The documentation comment of the declaration (3.1) supplies the summary, the description, and the `@param` / `@return` / `@example` texts.
- The signature (the kind of each parameter, its type, and its default value) is taken from the result of static verification (7.5).
- Default values are displayed as their source text and **must not be evaluated**, since evaluating them may have side effects.
- The default value of a parameter marked `!!` (6.10) is displayed as `<secret>` and must never be displayed in plaintext (12.8).
- The environments used are enumerated by the reachability analysis of 11.4, and each is shown as `envs list` shows it: its head in the notation of 6.7 (`#local`, `#golang:1.22`, `#./infra/builder.Dockerfile`) and its kind (`local`, `registry` or `recipe`), `#local` first and the others in order of their notation. When the enumeration yields only `#local`, the section is omitted.
- When the project file asks for confirmation before the function (Chapter 5), a `Confirmation:` section states the condition (`requires confirmation when env is prod or production`), and JSON output carries it as `confirm` (`null` otherwise). An editor hover shows the same.

Rendering rules:

- Function and parameter names are displayed in the kebab-case form of 11.2, the form the command line is written in: the parameter `out_dir` is shown as `--out-dir`. A function in a namespace is displayed by its function path as words, `db tools run-it` for `db.tools.run_it`; a completion candidate is the next word of the path (`db`, then `migrate`), or the qualified name once the word being typed has a `.`. An `_` that leads a name is kept, since a word on the command line that begins with `-` is read as an option: the function `_build_all` is shown as `_build-all`, and its parameter `_dry_run` as `--_dry-run`. The name as declared remains accepted (11.2). This holds wherever the CLI writes a name for a person to read or type — the help, the function list, usage errors and their suggestions (14.3), and completion candidates, except that a candidate for a word already typed with `_` keeps that form. JSON output carries names as declared (3.2), since a tool reads it against the declarations.
- In the usage line, a positional parameter is rendered `<name>`, a variadic parameter `[<name> ...]`, and a keyword parameter `[--name <Type>]`. A required keyword parameter (6.1) is rendered without the brackets, `--name <Type>`, and a flag (11.2) without the type, `[--name]`.
- In the parameter list, a required keyword parameter is marked `(required)` after its type, in place of a default value.
- A refined type (4.7) is shown as the type it refines with its predicates as written, each after its `where` or `where!!`, `--replicas : Number where it > 0 = 1`, a refined part of a composite type parenthesized, `Array<(Number where it > 0)>`. A type, or a part of one, that is a refined alias is shown by the alias's name, followed by what it stands for in parentheses: `--port : Port (Number where it >= 1 && it <= 65535) = 8080`, `Array<Port (Number where ...)>`. The usage line shows the type alone, a refined alias by its name: `[--port <Port>]`, `[--ports <Array<Port>>]`.
- A section with no content is omitted (no summary, no parameters, `#local` only, and so on).
- The function list holds the module's functions — declarations written as functions, and bindings whose value is a function — whether it declares them or re-exports them (Chapter 5). Plain value bindings are not functions the command line calls (11.2), and are not listed.
- A re-exported function is listed and described under the name the module publishes, from the declaration it names: the documentation comment, parameters and location are those of the file that declares it.
- The function list omits declarations marked `@hidden` (3.1), and shows only the name for functions that have no summary.

Text output (`--output text`, the default). For the declaration:

```lask
// Build the project and publish the artifact.
//
// The build runs in the image infra/builder.Dockerfile builds; the artifact is
// uploaded only when `--publish` is set.
//
// @param target   Build target name.
// @param out_dir  Directory the artifact is written to.
// @param publish  Whether to upload the artifact.
// @return The path of the produced artifact.
// @example lask run build release --out-dir dist --publish true
build(target: String, --out_dir: String = "dist", --publish: Bool = false): String =
  $[#./infra/builder.Dockerfile] make #{target} OUT=#{out_dir}
```

`lask run --module ci.lask build --help` outputs:

```text
build - Build the project and publish the artifact.

Usage:
  lask run build <target> [--out-dir <String>] [--publish]

The build runs in the image infra/builder.Dockerfile builds; the artifact is
uploaded only when `--publish` is set.

Parameters:
  target : String
      Build target name.
  --out-dir : String = "dist"
      Directory the artifact is written to.
  --publish : Bool = false
      Whether to upload the artifact.

Returns:
  String
      The path of the produced artifact.

Environments:
  #./infra/builder.Dockerfile  recipe

Examples:
  lask run build release --out-dir dist --publish true

Defined at ci.lask:12
```

`lask run --help` appends the function list to the CLI option help:

```text
Functions in main.lask:
  unittest         Run the unit test suite.
  doctest          Run the doctests.
  test             Run the unit tests and the doctests in parallel.
  install          Install the lask binary.
  uninstall
```

JSON output (`--output json`) is the structured form of the same information, intended for reuse by editor integration.

```json
{
  "kind": "function-help",
  "module": "ci.lask",
  "function": "build",
  "location": {"line": 12, "column": 1},
  "summary": "Build the project and publish the artifact.",
  "description": "The build runs in the image infra/builder.Dockerfile builds; the artifact is\nuploaded only when `--publish` is set.",
  "params": [
    {"name": "target", "kind": "positional", "type": "String",
     "default": null, "required": false, "secret": false, "doc": "Build target name."},
    {"name": "out_dir", "kind": "keyword", "type": "String",
     "default": "\"dist\"", "required": false, "secret": false, "doc": "Directory the artifact is written to."},
    {"name": "publish", "kind": "keyword", "type": "Bool",
     "default": "false", "required": false, "secret": false, "doc": "Whether to upload the artifact."}
  ],
  "returns": {"type": "String", "doc": "The path of the produced artifact."},
  "environments": [{"environment": "#./infra/builder.Dockerfile", "kind": "recipe"}],
  "examples": ["lask run build release --out-dir dist --publish true"]
}
```

- `kind` is `function-help` for the help of a single function, and `function-list` for the function list. The latter holds `functions`, an array of objects with `name`, `summary`, and `signature`.
- `kind` for a parameter is one of `positional` / `variadic` / `keyword`.
- `environments` holds one object per environment, `environment` (the head) and `kind`, as the `--output json` output of `envs list` names them (11.4).
- `default` is `null` for a parameter that has no default value, and `"<secret>"` for a parameter marked `!!`.
- `required` is `true` for a required keyword parameter (6.1), and `false` for every other parameter. A positional parameter is always required by its kind, so the field speaks only of keyword parameters.
- A field whose information is unavailable is `null`; a section that is omitted in text output is an empty array.

Output destination and exit codes:

- Help is written to stdout (the exception in 11.3). Diagnostics are written to stderr as usual.
- `0`: the help was displayed.
- `4`: the specified name is not a function the command line can call (11.2): no public symbol of the module has it, it names a plain value binding, or it names an `internal` declaration. The usage and, where possible, candidate names (14.3) are written to stderr as `E-CLI-USAGE`.
- `1`: the target module could not be parsed. Diagnostics are written to stderr and no help is displayed.
- Static errors (14.4) do **not** prevent help display. The help is rendered from the information that is available, a type that could not be determined is displayed as `?`, the diagnostics are written to stderr, and the exit code is `0`. Help is most needed while a module is broken, so this is a deliberate exception to the rule of 14.4 that static errors stop `run` / `eval`; no function is evaluated in this case either.
- For `lask run --help` / `lask eval --help` without a function name, the CLI option help must always be displayed with exit code `0`. If the target module cannot be loaded, the function list is omitted.

### 11.7 Synchronization (`sync`)

`sync` brings the dependency cache, the container images and the lock file in line with the program: it fetches and verifies the external dependencies declared in the project file (Chapter 5), materializes the container images the program requires (10.3), and records both in `lask.lock.json`.

Syntax:

```text
lask sync [--module <path>] [--frozen] [--prune] [<function>]
```

Rules (modules):

- `sync` resolves every declared dependency — including transitive dependencies — fetches it into the per-project cache (Chapter 5), and verifies it against its hash.
- A reference recorded as `rev` is resolved to a full commit SHA once and pinned thereafter. A subsequent resolution of the same reference to a different SHA is `E-IO-MODULE-REV-MOVED`.
- Fetched sources are stored content-addressed; re-running `sync` with an unchanged project file performs no network access for already-verified entries.
- A hash verification failure is reported as `E-IO-MODULE-HASH-MISMATCH` and the entry must not be placed in the cache.
- An entry whose lock record is stale (11.5) is pinned afresh: its new content is not held to the hash recorded for the old source.
- A direct dependency no `.lask` file of the project imports (11.5) is reported with a warning. With `--prune` it is removed first, as `deps rm` removes one (11.5): from `lask.json`, from the lock with the dependencies under it, and from the project's own cache.

Rules (images):

- `sync` materializes every image the program requires (10.3): every head reachable from the entry module, in the root project or in any dependency. Registry references are pulled and verified against their locked digest, and recipes are built, each for its `platform` if one is given.
- An image named only in a dependency's declarations that nothing reachable references is neither materialized nor recorded in the lock. The lock entry of an image nothing references any more is dropped.
- When any image fails to materialize, the images recorded in the lock are left as they were: no pin is added, replaced or dropped, and the summary reports the lock file unchanged (or updated for its modules only). A failed `sync` therefore never costs a pin that still worked.
- Images are content-addressed, so an image whose registry digest or image hash (10.3) is unchanged is not re-materialized.
- The images are materialized after the modules, since reading the program needs its modules; a program that does not compile keeps its modules synced and reports the static error. A project that declares no dependency still has its images materialized.
- When the program requires the egress proxy (10.12), `sync` materializes it with the other images and records it in the lock under its reference.
- `sync` executes no command inside the resulting containers, except the probe below.

Rules (command probes):

- After the images are materialized, `sync` probes the command words of every declaration whose words are probed (Chapter 5), in every module the program loads, whose image materialized: in a container of the image, run with the run options its environment evaluated to and the base directory mounted as for a command (10.5), `/bin/sh` reports for each word whether `command -v` finds it. Words declared on one image with different run options are probed in a container per set of options, and a word any of them finds is present. The result is recorded in the image's lock entry as `commands`.
- An image whose lock entry is unchanged and already records every word declared on it is not probed again, unless it is a recipe with `inputs`, whose contents the lock entry does not cover (10.3).
- A word the image does not provide is reported as `E-IO-COMMAND-MISSING`, naming the word, the image and the declaration, and `sync` exits with `3`. The images and their pins are still recorded, and so is the word as `"missing"`, so that `run` refuses the commands that use it (Chapter 5) until the declaration or the image is corrected.
- An image whose `/bin/sh` cannot be started provides none of its words: lask runs every command string through it (10.2), so each is recorded as `"missing"`, and the diagnostic says so.
- A probe that cannot be run for another reason, such as an engine that stops answering, records nothing for that image and is reported as the failure it is (`E-IO-ENV-RESOLVE`).
- Probe results are part of the lock: under `--frozen`, a probe that would change `commands` is `E-MODULE-LOCK-STALE`.

General rules:

- Apart from `deps add`, which fetches the source it records (11.5), `sync` is the only subcommand permitted to access the network or to start an image build. All other subcommands resolve modules and images exclusively from the cache and the lock file, except that `repl` may pull an image (10.3).
- Without `<function>`, `sync` brings the whole program in line. With it, only the images are limited, to those used on the call graph reachable from that function, by the rules of `envs list` (11.4), the egress proxy included when a runnable on it is given `egress`; a job that runs one task then waits for no image of another. It names a function the command line can call, as `run` takes it (11.2), and is resolved once the modules are synced, since reading the program needs them.
  - The modules are synced as without it, all of them.
  - The lock entries of the images the function does not use are left as they are, those nothing references any more included.
  - An image it uses is probed for every command word declared on it, whichever declaration uses the word, so its lock entry is the one `sync` without a function writes.
  - That the lock is out of date on the images it does not use is still told, as far as it can be without the container engine: an image the program requires that has no entry, a recipe whose recipe hash is not the one recorded, or an entry the program does not require. It is a warning, and under `--frozen` it is `E-MODULE-LOCK-STALE`, before any image is materialized. What takes the engine to tell, a digest or a command word of such an image, is left to `sync` without a function.
- `--frozen` fails instead of writing the lock file when resolution would change it — its modules or its images (`E-MODULE-LOCK-STALE`). It is the intended form for continuous integration: it asserts that the committed lock is what resolution produces. With `--prune`, a dependency it would remove is such a change, and nothing is written.

Progress and the summary:

- While it runs, `sync` reports on stderr what it is doing: a `Modules` and an `Images (<n>)` heading, each only when there is something under it, and for each module and image, when it starts (resolving, checking, pulling, building) and how it ended (`fetched`, `present`, `pulled`, `built`, `pruned`, or `failed` with its error code), with the time it took.
- On a terminal, the item in progress is a single line redrawn in place, with the latest detail: for a pull, how many of the image's layers are complete; for a build, the step that is running. Elsewhere each item is a timestamped line when it starts and when it ends, with a line every 30 seconds in between, so that a long pull is seen to progress. With `--log-format json` each of these is a JSON Lines event.
- When it ends, whether it succeeded or not, `sync` writes to stdout a `Modules` table — `NAME`, `SOURCE`, `REQUESTED`, `REV`, `HASH`, `STATUS`, `TIME`, as in `deps list` (11.5) — and an `Images` table — `ENVIRONMENT`, `KIND`, `PINNED`, `REQUIRED BY`, `STATUS`, `TIME`, as in `envs list` (11.4) — then one line counting both by status, the total time, and whether `lask.json` and `lask.lock.json` were updated. With `--output json` the summary is one object, `modules` and `images`.
- The diagnostic of each failure follows on stderr in full, and the images the lock no longer records are named as kept on the container engine.

Exit codes:

- `0`: the operation completed successfully.
- `1`: the project file or the lock file is missing (while dependencies are declared), malformed, stale under `--frozen`, or violates the schema (Chapter 5); a policy violation was detected before fetching; or the program has a static error.
- `3`: a fetch, verification, or image materialization failure, or a declared command missing from its image (network failure, `E-IO-MODULE-HASH-MISMATCH`, `E-IO-MODULE-REV-MOVED`, `E-IO-IMAGE-DIGEST`, `E-IO-IMAGE-MISSING`, `E-IO-COMMAND-MISSING`).
- `4`: CLI usage error.

### 11.8 Command Invocation (`cmd`)

`cmd` invokes a command declared by the target module (Chapter 5) in that command's declared environment, without evaluating a function.

Syntax:

```text
lask cmd [--module <path>] [lask options ...] <command> [args ...]
lask cmd --help [--module <path>]
```

Name resolution rules:

- `<command>` is resolved against the command words the target module has — those it declares, `internal` ones included, and those it imports (Chapter 5) — by exact text. The `-` to `_` mapping of 11.2 must not be applied: this is a program name and not a function name, so `lask cmd docker-compose up` resolves the command word `docker-compose`.
- A name that is not a command word is a CLI usage error (`E-CLI-USAGE`), and the diagnostic must name `lask cmd --help`. It may carry candidate command words (14.3).
- No option for supplying or overriding the execution environment is provided (11.1, 10.4).

Argument boundary rules:

- Options of `lask` itself must be placed before `<command>`, following the boundary rule of 11.2.
- All tokens after `<command>` are passed to the program verbatim, with no interception. Unlike 11.2 there is no exception for `--help`: `lask cmd go --help` must reach the program (11.6). A `--` is passed on as well: `lask cmd kubectl exec pod -- sh` gives kubectl its `--`.
- A `--` before `<command>` ends the options of `lask`, and the token after it is `<command>`: `lask cmd -- kubectl get pods`.
- Arguments are not decoded. `--arg-decode` (11.2) does not apply, and an argument is the string the invoking shell produced.

Execution rules:

- The program is executed with `<command>` as its first argument vector entry and the following tokens as the remaining entries, each preserved as one argument. No shell is created and no shell metacharacter is interpreted. This differs from a command execution expression (6.6), which passes one string to a shell inside the environment, and it is why `cmd` cannot lose or re-split an argument containing whitespace.
- The command's environment is evaluated before the program starts. It can reach no effect (Chapter 5), so the evaluation runs nothing and reads nothing from the standard input, which is the program's. A failure to evaluate it — a process variable it reads being unset, for instance — is an error before the program starts.
- Working directory and environment variable rules are those of 10.5 and 10.6.
- `cmd` must not pull or build an image (10.3). An absent image is `E-IO-IMAGE-MISSING`, and the diagnostic must name the subcommand that materializes it.
- `cmd` requires a lock file covering every declared dependency, on the same terms as `run` / `eval` / `envs` (Chapter 5).

Stream rules:

- The program's stdin and stdout are always those of the `cmd` process. `cmd` produces no evaluation result, so its stdout belongs to the program (11.3), and `lask cmd` can therefore be piped exactly as the program it runs can.
- When stdin, stdout and stderr are all terminals, stderr is attached to the program as well, and a terminal is allocated in the `container` profile so that prompts, pagers and progress rendering behave as they do when the program is run directly.
- Otherwise the program's standard error is relayed as the command execution log (12.3). The relay is applied to standard error only: relaying standard output would either duplicate it or withhold it from the pipe, and interactivity and pipeability both take precedence over the completeness of the relay.
- The start line and the exit line of 12.3 are emitted in every case, so every invocation is recorded with its environment, its argument vector and its exit status. The start line writes the argument vector as POSIX shell words separated by spaces: an entry made only of ASCII letters, digits and `_@%+=:,./-` is written as it stands, and any other entry, the empty one included, is single-quoted (`'` inside written `'\''`, as `shell_quote` does; 15.5). So `lask cmd echo 'a b'` is recorded as `echo 'a b'` and `lask cmd echo a b` as `echo a b`.
- `INT` and `TERM` are forwarded to the program, and the container must be removed on exit, including on signal (11.12).

Exit code rules:

- The program's exit code becomes the process exit code as is, consistent with the exit code contract of 11.3 and subject to the overlap of exit codes stated there.
- Failures before the program starts follow the existing classification: `1` for a static error, `3` for an external I/O error, `4` for a CLI usage error.

Rules (`--help`):

- `lask cmd --help` (or `-h`), with no command name, displays the CLI option help followed by the list of command words, in the way `lask run --help` lists functions (11.6).
- The list holds every command word the target module has, declared or imported: the name, its resolved environment, and whether the image is present on the target daemon. The environment is written as `lask run --help` and `envs list` write one (11.4, 11.6), its head and its kind. Structured output is available with `--output json`, which gives the kind of the resolved environment, `docker` or `local`, and its target.
- An environment that cannot be evaluated is reported with the failure in place of its target, and the listing continues.
- The list is produced with no network access and no build, on the same terms as `envs` (11.4).
- The option help is displayed whatever state the target module is in. When the module does not compile, its diagnostics go to stderr, the list is omitted, and the exit code is `0`.

Execution example:

```text
$ lask cmd --help
Usage: lask cmd [--module PATH] [--output text|json|pretty-json] [--log-format text|json] [--trace-id ID] [--no-color]
                [--summary] [--otlp-endpoint URL] [-h|--help] [COMMAND] [ARGS...]
...

Commands in main.lask:
  go         #golang:1.25                 registry
  npm        #node:20.20.2-alpine3.23     registry
  terraform  #hashicorp/terraform:1.16.2  registry  MISSING (lask sync)
  mv         #local                       local

$ lask cmd go test ./... > report.txt
2026-09-12T12:56:40.217Z [#golang:1.25:1] $ go test ./...
2026-09-12T12:56:41.002Z [#golang:1.25:1] 2| warning: unused variable
2026-09-12T12:56:41.002Z [#golang:1.25:1] exit 0
```

### 11.9 Interactive Session (`repl`)

`repl` reads the target module once at start and then accepts one input per line. Each input is a session command, a top-level declaration, or an expression.

When `--module` is not given and no `main.lask` is found (11.1), the session starts from an empty module: its target module is `main.lask` in the execution directory, which is the base directory (10.5), and the session holds only the built-ins and what is typed at the prompt. Once that file is written, `:reload` reads it. A `--module` that names no file is still `E-CLI-USAGE`.

Input rules:

- An input starting with `:` is a session command. No declaration or expression starts with `:`, so an unknown command is reported as such (`unknown command ':foo'`) and is never parsed as code.
- A declaration is added to the session if the session still compiles with it; otherwise its diagnostics are reported and the session is unchanged.
- An expression is evaluated against the session and its result printed. It is not kept in the session.
- A diagnostic in what was typed at the prompt is placed in that input, as `<repl>:<line>:<column>`, line 1 being the input's first line, and not in the target module, whose file does not hold it.
- The target module's text is the one read at start or by the last successful `:reload`. Imported modules and the lock file are read from disk on every input, so a change to them takes effect without a reload.
- Standard input is the session's input, not a value (9.2). A declaration or an expression typed at the prompt that names `stdin` is an undefined reference error (`E-NAME-UNDEFINED`) and changes nothing. A function of the target module, or of a module it imports, that names `stdin` is still loaded and can be called; there `stdin` is the empty string.

Session commands:

| Command | Meaning |
| --- | --- |
| `:help`, `:h`, `:?` | List the session commands and what may be typed. |
| `:reload`, `:r` | Read the target module again (below). |
| `:quit`, `:q`, `:exit` | End the session. End of input does the same. |

A session command takes no arguments; one given arguments is an error and changes nothing.

Reload rules (`:reload`):

- The target module is read again and compiled on its own, without the session's declarations.
- If it compiles, the declarations typed at the prompt are re-applied to it in the order they were typed, and the result replaces the session.
- Re-applying a declaration compiles it and does not evaluate it, and expressions are not replayed. A reload therefore runs no function and no command.
- A reload is all or nothing. If the target module does not exist, does not compile, or no longer compiles with one of the declarations typed at the prompt (because the module now defines the same name, or no longer defines a name the declaration uses), the diagnostics are reported, naming that declaration in the last case, and the session is kept as it was before the reload, module text and declarations alike. A reload never discards what was typed at the prompt.

Execution example:

```text
$ lask repl
lask> double(n: Number): Number = n * 2
lask> double(size())
6
            (main.lask is edited: size() now returns 5)
lask> :r
Ok, reloaded main.lask. (1 REPL declaration re-applied)
lask> double(size())
10
```

### 11.10 Secret References (`secrets`)

`secrets` reports on the secret references (9.8) in the process environment: which variables hold one, and whether the stores they name can be reached, logged in to and read from. It is meant to be run before a task, on the machine and with the environment the task will run with.

```text
lask secrets list  [--module <path>] [<function>]
lask secrets check [--module <path>] [<function>] [--read]
```

Scope:

- Without a function, every variable of the process environment is considered, and no module is read: `secrets` also works outside a project.
- With a function — one the command line can call, as `run` takes it (11.2) — only the variables it can read are considered: the names given as string literals to `get_env`, `find_env` and `get_env_or` in the declarations it reaches, and in the environments of the module's command declarations. Reachability over-approximates as in 11.4. When a name is computed, or one of these functions is passed as a value, any variable may be read, and every variable is considered.
- Neither subcommand prints a secret value or a credential.

`list`:

- Reports each variable in scope that holds a reference: its name, the scheme, the reference, and whether the reference is well formed and its store enabled and configured. It makes no request to any store.
- It exits `0`: it reports, and a problem it finds is reported as a status, not as a failure.

`check` goes through each store in stages and stops a store at its first failed stage; the references to a store that stopped are reported as skipped:

| Stage | What is established |
| --- | --- |
| `config` | The scheme is enabled in `LASK_SECRETS` and the store is configured (9.8). |
| `reachable` | The store answers and can serve reads. Reported as skipped for a store that has no such notion. |
| `auth` | The credentials log in. The report names the method and, where the store has them, the identity, the lifetime and the policies of the session. |
| each reference | As far as the store can tell without reading the value: the credentials may read the path, it exists and, where the store keeps versions, the version exists. The value is not read, and the report says what was not established. |

What each store is asked at each stage:

| Scheme | `config` | `reachable` | `auth` | each reference |
| --- | --- | --- | --- | --- |
| `vault` | `VAULT_ADDR`, credentials | `sys/health` | token lookup, AppRole login | `sys/capabilities-self`, the key/value metadata |
| `aws-sm` | region, credential source | skipped | credentials obtained, STS `GetCallerIdentity` | `DescribeSecret`: the secret and its version stage or id exist; the read permission is not established |
| `aws-ssm` | region, credential source | skipped | credentials obtained, STS `GetCallerIdentity` | `DescribeParameters`: the parameter exists and has the version; a label and the read permission are not established |
| `op` | `op` on `PATH`, the Connect pair | skipped | `op whoami`, except through Connect; through the app, a session the app has not opened yet is not a failure | `op item list`: the vault has the item; the field is not established |
| `keychain` | the tool on `PATH` | skipped | none: the user's own keychains | macOS: the item, without its data; the Secret Service: not established, since an item cannot be looked up there without reading it |

For a store whose description is withheld from the credentials (AWS without `DescribeSecret` or `DescribeParameters`), a reference is reported `ok` with existence not established.

- The stores checked are those enabled in `LASK_SECRETS` and those the references in scope name, so that a store can be checked before any variable refers to it.
- A reference is not read by default, because reading can have effects: a store that issues a credential on every read issues one. `--read` also reads each reference and checks that its field exists; a credential issued by that read under a lease is revoked at once.
- It exits `0` when every stage and every reference passed, and `3` otherwise (14.8).
- With `--output json`, the report is one JSON document on stdout: `{"stores": [...], "malformed": [...]}`, where each store has its `scheme`, `target`, `stages` and `references`, and each stage or reference has a `status` of `ok`, `NG` or `skipped`, a `message`, and the error `code` when it failed.

Example:

```text
$ lask secrets check deploy
vault  https://vault.example.com
  config     ok  enabled in LASK_SECRETS, https://vault.example.com
  reachable  ok  active, v1.20.4
  auth       ok  approle, ttl 1h, policies [default, deploy]
  AWS_ACCESS_KEY_ID  vault://aws/creds/deploy#access_key  ok  readable (value not read)
  SSL_KEY            vault://secret/cert?version=3#key    NG  E-IO-SECRET-NOT-FOUND: vault: 'secret/cert?version=3': version 3 does not exist or was deleted (latest 2)
```

### 11.11 Formatting (`fmt`)

`fmt` rewrites `.lask` source in a single style without changing the program it denotes.

```text
lask fmt [--module <path>] [--check] [<path> ...]
lask fmt --stdin [--check]
```

Targets:

- Each `<path>` is a file, or a directory whose `.lask` files are formatted, recursively. Without one, the target is the directory of the entry module (`--module`, default the `main.lask` found as 11.1 describes): the whole project.
- A directory whose name begins with `.` is not entered — among them `.lask`, where external dependencies are cached (11.5). A symbolic link found in a directory is not followed, to a file or to a directory: what it leads to is formatted where it is, and may be outside the project. A `<path>` that is itself a link is taken as what it leads to.
- With `--stdin`, standard input is formatted to standard output instead, and no `<path>` may be given.

What changes, and what does not:

- Spacing is normalized: one space around binary operators, `=` and `->`, after `,` and `:`, and none inside brackets, except the braces of a record literal, an import list, a command word list or the run options of an environment expression, which take one space inside unless they are empty (`{ "a": 1 }`, `import { a, b } from "lib"`, `command { "go" } on #golang:1.25`, `#alpine:3.22.2{ network: "none" }`).
- Indentation is two spaces per level. `else`, `catch` and `finally` follow the closing brace of the block before them on its line.
- Each statement, declaration and `case` arm is on a line of its own. A block or a `case` whose content the source writes on the line of its braces keeps it there.
- Line breaks inside an expression stay where the source has them, and only there: between the items of a bracketed list, before its closing bracket, and around a binary operator, `?`, `:`, `=`, `->` and the `where` or `where!!` of a refinement. No line is broken or joined for its length. A continuation line that begins with an operator is indented one level, unless the expression starts a line of its own, whose indentation it then keeps:

  ```lask
  greet(name: String): String =
    "  hello, #{name}  "
    |> trim
  ```

- A `,` after the last item of a list (6.5) is kept when the closing bracket is on a line of its own, and removed when it is not.
- A `within` or `=` that the source begins a line with, in the header of a declaration (Chapter 5), begins a line, indented one level.
- The `->` of `case` arms that the source writes in one column stay in one column.
- Comments are kept, each with the declaration, statement, `case` arm or list item it stands above or beside, so a documentation comment (3.1) stays directly above its declaration. A comment that ends a line keeps the space the source puts before it, so a column of such comments stays aligned. An item with a comment in any other place is kept exactly as written.
- Runs of blank lines become one blank line; a blank line is never added.
- Literals keep their spelling (raw or interpreted strings, escapes, number digits). The command string of a command expression (6.6) is kept exactly as written, since its text is the command; its environment in `[...]` and the expressions of its holes are formatted as any other expression, with no space inside their brackets (`$[#alpine:3.22.2{ network: "none" }] echo #{name}`). A command string written on the line after its head is placed there, indented one level deeper than the line of the head, which keeps it deeper (6.6). A braced command written on one line takes one space inside its braces (`${ uname -s }`), which leaves its command string as it was, since that string is trimmed (6.6); one that spans lines, or whose string ends in an escaped space (`\ `), is kept as written. An environment or a hole that spans lines, and a command expression with a comment in it, are kept as written. Parentheses are kept.
- Formatting is idempotent: formatting a formatted file changes nothing.

Rules:

- A file with a syntax error is left as it is, and its diagnostics are reported as `check` reports them (14.3). The other files are still formatted.
- Before a file is written, the result is checked to lex to the same tokens and comments, and to parse to the same module, as the source. A result that fails this check is a defect of the implementation: the file is left as it is and the failure is reported.
- The files that were changed (with `--check`, the files that are not formatted) are listed on stdout, one per line, or as a JSON array of paths with `--output json`.
- It exits `0` when nothing failed; with `--check`, only when every file is formatted already. A file that does not parse, or is not formatted under `--check`, exits `1`; a file that cannot be read or written exits `3` (14.8); a `<path>` that does not exist is a CLI usage error and exits `4`.

Example:

```text
$ lask fmt --check
lib/deploy.lask
main.lask
$ lask fmt
lib/deploy.lask
main.lask
$ lask fmt --check
$
```

### 11.12 Signals

`run` and `eval` stop on SIGINT and SIGTERM as a `timeout` stops a body it abandons (8.7, 15.7): what is running is stopped, and every `finally` block runs before lask exits. A second signal stops lask at once. SIGKILL cannot be handled by the process it kills, so the containers a killed invocation leaves are removed by another process, the reaper.

Graceful stop:

- The first SIGINT or SIGTERM a `run` or `eval` receives while it evaluates abandons the evaluation (8.7). The command running is stopped, and the `finally` blocks of the evaluation run (8.10), innermost first, as do those of every computation it started with `async`, each of which is cancelled. No `catch` block sees it. A line on stderr says the signal was received and that a second one stops at once.
- When they have ended, the run fails with `E-RUNTIME-INTERRUPTED` (14.5), whose `Error` has `code` `128 + n` for the signal `n`: `130` for SIGINT and `143` for SIGTERM, as a shell reports a command a signal ended. The containers the run started have been stopped and removed with their commands (8.7), and the networks of `egress` are removed (10.12).
- What has not started does not start: the run does not go on past the abandonment. Computations nothing awaited are cancelled rather than waited for (6.3), and are not reported as `W-ASYNC-UNAWAITED`.
- A signal that arrives before the evaluation starts, or after it has ended, is not handled this way.

Immediate stop:

- A second SIGINT or SIGTERM while the graceful stop is under way stops lask at once, with the same exit code. No further `finally` block runs. The processes the run's commands started are killed (`SIGKILL`), and no process is started after that. The containers are left to the reaper.

The reaper:

- Every container lask starts — the container of a command, of a `with_container` session (15.5), of `cmd` (11.8), of a probe (11.7) and of the egress proxy (10.12) — is labelled with the invocation that starts it, `io.lask.owner=<host>:<pid>` (the networks and proxy of `egress` keep their label of 10.12).
- Before it starts its first container, an invocation starts the reaper: a process of its own, outside the terminal's process group so that the signal that stops lask does not stop it, which ignores SIGINT, SIGTERM and SIGHUP. The reaper waits for the invocation to end.
- An invocation that ends in any other way than at once tells the reaper so, and the reaper exits doing nothing. When the invocation ends without telling it — it was killed with SIGKILL, it stopped at once on a second signal, or it failed in a way that skipped its clean-up — the reaper force-removes every container labelled with it, and the containers and networks of its `egress`.
- What the reaper cannot do is not done: a reaper that is killed itself (as by a SIGKILL sent to every process of a session or a control group) removes nothing, and the processes of `local` commands are not containers and are not its concern. The networks and proxy of `egress` such an invocation left are still removed by a later invocation (10.12).

`cmd`:

- `cmd` (11.8) does not stop on a signal: SIGTERM is passed on to the program it runs, and SIGINT reaches it from the terminal. Its exit code is the program's.

### 11.13 Servers (`lsp`, `otel`)

`lsp` and `otel` each start a long-running server with `serve`:

```text
lask lsp serve
lask otel serve [--detach] [--ui-port <n>] [--otlp-port <n>]
lask otel stop
```

- `lsp serve` is the language server of editor integration (11.1), on stdin and stdout, which is how an editor starts it.
- It checks a document as the entry module of the project it is in. The project is the nearest directory at or above the document's that holds a `main.lask` or a project file (Chapter 5), or the document's own directory when none does. That directory is the base directory (10.5): its project file, lock file and dependency cache resolve the document's imports, while the document's local imports remain relative to its own directory. A module of a project that is not its entry module, such as `lab/k3s.lask` that `main.lask` imports, is so checked as the project reads it, with the project's dependencies, rather than as a project of its own directory. The project file's `confirm` entries name functions of the project's `main.lask` (Chapter 5), so such a module, when the project has a `main.lask`, is not checked against them. `--module` (11.1) is unchanged: the command line takes the directory of the module it is given.
- Its navigation resolves a name as the checker does (7.2), in every module the program loads, a dependency's included. Go to definition and find references cover local bindings, top-level declarations, type aliases, access declarations, classes and their methods (an instance's method is a reference to its class's), names qualified through namespaces, namespaces, the paths of imports, and command words, a command word's declaration being the command declaration that registers it (5).
- Rename rewrites a name in every module of the project that writes it, and only under that name: a name an import binds it to (`as`) is left as it is. It refuses what it cannot rename without changing the program: a declaration in a dependency, which is read-only; a module or a command word; a keyword parameter, which callers and the command line write; a new name that is not a name of the same kind (a lower-case name for a value, an upper-case one for a type or an access declaration) or that is a keyword or reserved; a new name a module that writes it already has (`E-NAME-DUPLICATE`); and one that a local binding would take, or that would take a name from what it stands for now.
- It reads the editor's settings under `lask`, when the editor gives them at start or on a change: `inlayHints` (a boolean, `true` when left out) says whether the environment dispatch derives for a command expression (10.9) is shown as an inlay hint. A setting left out keeps the value it had, and turning hints on or off asks the editor to fetch them again, when it can be asked.
- `otel serve` runs, on the container engine (10.2), a viewer the traces and the logs of runs can be sent to (12.10, 12.11): an OpenTelemetry collector, Tempo to keep the traces, Loki to keep the logs and Grafana to look at them, in one container (`grafana/otel-lgtm`, pinned to a version and digest). It is meant for looking at runs on a development machine or in a CI job, not for keeping them: nothing is kept once it stops.

`otel serve`:

- Pulls the image when the engine does not have it, reporting its progress on stderr. This is the one image lask pulls outside `sync` (11.7): it belongs to lask, not to a project, and needs no module.
- Runs the container as `lask-otel`, labelled `io.lask.server=otel`, publishing Grafana on `--ui-port` (3000 by default) and the OTLP/HTTP endpoint on `--otlp-port` (4318 by default), on the loopback interface only, since its Grafana lets anyone who reaches it in without signing in.
- Once every part of the container is up, writes to stdout where Grafana is, links to the traces and to the logs of lask runs in it, the endpoint, how to send a run's trace there (`--otlp-endpoint`, or `OTEL_EXPORTER_OTLP_ENDPOINT`), and how to stop it.
- Without `--detach`, runs until SIGINT or SIGTERM, or until `otel stop` stops the container, then exits `0`; on a signal, it stops the container first. The container is removed as it stops.
- With `--detach` (`-d`), returns once the container is up, exit code `0`, and leaves it running until `otel stop`. A signal before it is up stops the container.
- When `lask-otel` is already running, starts no other and is `E-IO-ENV-RESOLVE` (exit code 3).
- An engine that cannot be reached, an image that cannot be pulled, or a container that does not start — a port in use, say — or that stops on its own other than by being stopped, is `E-IO-ENV-RESOLVE` (exit code 3), with the last lines the container wrote. A container that does not come up is stopped.

`otel stop` stops the running `lask-otel` — only a container of that name with that label — waiting up to 5 seconds before it is killed, and the container is removed as it stops. When none is running, it says so on stderr and exits `0`, so that it can end a CI job whatever happened before it. An engine that cannot be reached, or a container that cannot be stopped, is `E-IO-ENV-RESOLVE` (exit code 3).

## 12. Observability

This chapter defines the means of observing execution.

### 12.1 Observation Targets and Design Principles

Observability is the requirement to provide, in a consistent format, the information needed for understanding execution, failure analysis, and operational auditing.

Implementations must treat at least the following as observation targets.

- Function call boundaries (start, end, failure)
- Environment execution boundaries (`#local` / image and recipe heads)
- External command execution (start, exit code, output summary)
- Type validation and runtime diagnostics

Design principles:

- Low intrusiveness: the presence or absence of observation must not change the language semantics (Chapters 7, 8).
- Correlatable: logs and events belonging to the same execution must be traceable.
- Machine-readable: at least one structured format (JSON etc.) must be provided.
- Secret protection: sensitive information must not be exposed by default.

### 12.2 Execution Log

The execution log is time-series diagnostic information and must contain at least the following fields.

- `timestamp`: time (UTC recommended)
- `level`: `debug` / `info` / `warn` / `error`
- `traceId`: the identifier defined in 12.5
- `message`: human-readable message
- `context`: arbitrary auxiliary information (function name, module name, environment kind, etc.)

In JSON (`--log-format json`), a line is one object with these five fields under these names. `context` is an object; for `run` and `eval` it holds at least `module` and `function`, the module and the name of the function the command line called:

```json
{"timestamp":"2026-07-23T10:15:04.123Z","level":"info","traceId":"...","message":"retry: attempt 1 of 3 failed with code 7; retrying in 2s","context":{"module":"main.lask","function":"deploy"}}
```

Output rules:

- `info` and below are classified as operational logs, and `warn` / `error` as diagnostic logs.
- `error`-level logs must be cross-referenceable with the corresponding failure event (12.6).
- The line format of the default text display is implementation-defined. However, each line contains `level` and `message`, and the command execution log (12.3) follows the text-format provisions.
- When `--log-format json` is specified, logs, command execution logs, error diagnostics, and execution events output to stderr must be output as JSON Lines (one object per line) (canonical form). The line kind can be discriminated by the presence of fields (`kind` = execution event (13.3), `code` + `stage` = diagnostics (14.3), which are advisories when they also carry `severity: "warning"` (14.2) and errors otherwise, `stream` / `event` = command execution log (12.3), `summary` = run summary (12.9)).

### 12.3 Command Execution Log

During execution of `run` (8.7), the implementation must relay the child process's standard output and standard error to its own stderr in real time as the command execution log. The relay is performed in parallel with the capture into `CommandResult` (8.7) and must not affect the evaluation result (value semantics).

Relay rules:

- The relay is performed sequentially line by line (line buffering). Output must not be accumulated until the child process exits.
- The targets are `run` / `eval` execution and `cmd` (11.8). The relayed content is identical regardless of which sugar (`$`, `$1`, `$2`, `$*`) was used for execution.
- For `cmd` (11.8), the start line and the exit line are always emitted. Standard output is never relayed, because it is the program's own output channel and is passed through unchanged; standard error is relayed as `2|` lines unless all three streams are terminals, in which case it is attached to the terminal directly, a prefixed line-buffered relay being unable to carry a prompt, a pager, or a progress display.
- For each command execution, a 1-based sequence number (execution number) that is unique within the top-level execution is assigned. Execution numbers are not duplicated even under concurrent execution (`async`).
- Each log line contains a timestamp and an environment summary with the execution number. The executed command is recorded only on the start line; subsequent lines are correlated by the execution number (the command is not recorded on every line).
- The secret masking of 12.8 applies to relayed content. Output volume limits and suppression measures (rate limiting, suppression options, etc.) may be provided as implementation-defined.

Text format (default):

Each line is output with the following structure.

```text
<timestamp> [<environment summary>:<execution number>] <kind> <content>
```

- `timestamp`: UTC ISO 8601 format.
- Environment summary: follows the notation of environment expressions (6.7). `#local`, `#<image>` (registry reference), `#./<path>` (recipe).
- Execution number: the sequence number assigned by the relay rules.
- Kind: `$` (start line; records the executed command string as the content), `1|` (child process's standard output), `2|` (child process's standard error), `exit <code>` (exit, with exit code), `killed` (the command was abandoned and stopped before it exited; 8.7). `1` and `2` are file descriptor numbers (the same scheme as the stream specifiers in 6.6).
- The start line (`$`) must be emitted for every command execution, and so must exactly one of the `exit` line and the `killed` line. The command string on the start line may be truncated to an implementation-defined length.

Output example:

```text
2026-07-23T10:15:04.123Z [#golang:1.22:1] $ go build ./...
2026-07-23T10:15:04.320Z [#golang:1.22:1] 1| compiling module...
2026-07-23T10:15:04.751Z [#golang:1.22:1] 2| warning: unused variable
2026-07-23T10:15:05.002Z [#golang:1.22:1] exit 0
```

JSON format (with `--log-format json`):

- Each line of the command execution log is output as one object of the JSON Lines of 12.2.
- Required fields for all lines: `timestamp`, `level`, `traceId`, `exec` (execution number).
- Start line: in addition to `event: "start"`, `command` (the executed command string) and `env` (the metadata representation of 13.1) are required. `spanId` identifies the execution's span, and `parentSpanId`, when present, the span of the function call that ran it (12.10).
- Relay lines: `stream` (`1` or `2`) and `message` (the line's content) are required. `command` and `env` may be omitted (correlated with the start line via `exec`).
- Exit line: `event: "exit"` and `code` (exit code) are required.
- Killed line: `event: "killed"` is required. It has no `code`: the command did not exit on its own.

Level rules:

- Relay lines (`1|`, `2|`) and the start line (`$`) are `info`.
- `exit` is `info` when the exit code is `0`, and `warn` when non-zero.
- `killed` is `warn`.

### 12.4 Stack Traces

Implementations must be able to generate and record stack traces at all times upon execution failure. Generated stack traces must satisfy the following.

- Contain at least function names, call order, and, where possible, source positions (line/column or span).
- When crossing asynchronous boundaries (`spawn` / `await`), the parent-child relationship must be traceable.
- Failures involving command execution (`run`) may include the environment kind and a summary of the executed command.
- This implementation writes one frame per function the failure leaves, innermost first, as `at <name> (<module>:<line>:<column>)`. The position is where in that function the failure was: the expression that failed in the innermost frame, and the call the failure came out of in each frame after it. A function the language makes rather than the user names is shown by what made it: `lambda` for `\(x) -> e`, `async` for the computation of `async e` (6.3), and `try` and `finally` for the blocks of `try` (6.9). A function a block declares (6.5) is shown by its name. Its generated name, such as `<async@4:7>`, is what names it in a `FunctionRef` (13.2).

Omission rules:

- Internal runtime frames may be omitted in user-facing display.
- However, even with omission, the frames necessary to identify the cause of the failure must be retained.

### 12.5 Trace Identifier

The trace identifier `traceId` is an identifier for correlating observation information of the same execution unit.

Generation and propagation rules:

- When the CLI's `--trace-id` is specified, that value is adopted.
- Otherwise, when the environment variable `TRACEPARENT` holds a W3C Trace Context `traceparent` value, its trace identifier is adopted, and the run continues the span it names (12.10). A job that is itself traced puts its steps in one trace this way.
- When neither is given, the implementation automatically generates an identifier unlikely to collide.
- Logs, events, and errors belonging to the same top-level execution share the same `traceId`.

Consistency rule:

- Multiple top-level executions must not be mixed under a single `traceId`.

### 12.6 Execution Event Output

Execution events are represented in the `ExecutionEvent` format of 13.3.

Event emission rules:

- Emit a `CallEvent` when a function call starts.
- Emit a `ReturnEvent` on normal termination.
- Emit a `FailEvent` on failure termination.

Minimum guarantees:

- Each `CallEvent` must ultimately correspond to exactly one `ReturnEvent` or `FailEvent`.
- Event order must preserve causal order for the same function execution.
- When command execution (`run`) is involved, the `ArgumentsSummary` may include an environment kind summary.
- Even when a failure is caught by `try` / `catch` (6.9), the `FailEvent` corresponding to the failed function call is emitted. Catching must not cancel the event.

### 12.7 In-flight Diagnostics

Implementations may provide progress diagnostics for long-running executions or interactive modes.

Targets:

- `lsp serve`: analysis start/completion, error counts, re-analysis triggers
- `repl`: evaluation start/end, summary of the most recent error
- `run` / `eval`: execution stages (resolution, type validation, evaluation, external command execution)

Rules:

- In-flight diagnostics must not corrupt the primary result (the stdout output of `eval`).
- Human-oriented progress display must be output to stderr or a dedicated channel.
- When `--log-format json` is specified, progress diagnostics may be output as structured events.

### 12.8 Protection of Sensitive Information and Retention Policy

Because sensitive information may be mixed into observation data, implementations must satisfy the following.

- Values the program has declared sensitive — credentials, private keys, and tokens, marked as secret bindings (6.10) — are masked or removed.
- Command arguments are summarized as necessary, avoiding full-text output.
- Even on authentication failure at an external boundary, the secrets themselves must not be output.

Masking mechanism:

- A value is in scope for masking once it is registered as sensitive. Registration happens for every value bound to a `!!`-marked name, and for every explicit `mark_secret` call (6.10).
- Registration is opt-in and is never inferred from a value's origin. In particular, reading a value with `get_env` (15.9) does not register it: most environment variables (a region, a log level) are not sensitive, and masking them would degrade the usefulness of logs without improving safety. A credential read from the environment is marked at its binding, as in `--secret_key!!: String = get_env("...")`.
- The one exception is a value resolved from a secret reference (9.8), which is registered when it is resolved. It is not inferred: the environment declared the value secret by holding a reference to it rather than the value.
- Registration is by value, not by name, type, or source: masking is applied by finding registered values as exact substrings of observation data and replacing each match with a fixed mask, regardless of which command, binding, or interpolation the value passed through to get there.
- A registered value shorter than 8 characters is matched only where it stands as a word of its own: an occurrence preceded or followed by a letter, a digit or `_` is left alone. A value that short found inside another word is not the secret appearing, and masking it there would hide unrelated output while the letters around the mask gave the secret away (`none***istent` for `x`). A value of 8 characters or more is matched wherever it appears.
- Masking is applied to everything the implementation writes to stderr, at the point it is produced: the execution log (12.2), the command execution log (12.3: the logged command text, the environment metadata, and relayed output lines), execution events (12.6: arguments, results and error values), and error diagnostics (14.3: the message, the error value and the stack trace), including a failure reported in an advisory. The message of a failed command execution is its stderr (6.6), so a secret a command prints reaches the final diagnostic as well as the relayed lines.
- Masking is never applied to a `CommandResult`'s `stdout` / `stderr` (8.7) or to any other value as observed by the running program — an error value caught by `try` / `catch` (6.9) included — nor to `eval`'s primary result on stdout (9.5/11.3): those must remain faithful to the real value.
- A registered value that contains a line break is also registered line by line, since output is relayed one line at a time (12.3) and the whole value never appears within one line. A line shorter than 8 characters is not registered on its own: it is a fragment rather than a credential, and masking it would hide unrelated output.
- Because matching is by exact substring, a value that has been transformed (case conversion, replacement, slicing, encoding, hashing, ...) since registration is no longer found and is not masked. This is a known limitation, not a defect: full protection would require tracking sensitive values through transformations (taint tracking), which this specification does not require of implementations.

Retention policy:

- The implementation shall define default retention periods and size limits.
- Rotation must not break event consistency (12.6).
- Where audit requirements exist, a tamper-evident storage format may be adopted.

### 12.9 Run Summary

With `--summary`, `run`, `eval` and `cmd` (11.8) end with a summary of the run, the last thing written to stderr. A long log shows what is running; the summary shows, in a few lines at its end, what ran and how each part ended, which is what a CI job's log is read for afterwards.

Rules:

- The summary is written however the run ends: when it succeeds, when it fails, after the failure is reported (14.3), and when it is stopped by a signal (11.12). It does not change the exit code (11.3) or anything written to stdout. A run that ends before it starts, on a usage error or a module that does not compile, has no summary.
- It covers the run from the start of evaluation: the function the command line called (or, for `cmd`, the command word), the module, how the run ended (`succeeded`, `failed` with its exit code, or `interrupted` with the exit code the signal gave), and how long it took.
- It has one row per command execution, in execution-number order (12.3): the execution number, the environment summary, the command, how long it ran, and how it ended — `exit <code>`, `killed`, or `unfinished` for one the log has no end line for. The rows are read off the command execution log, so they hold what its start and end lines hold, masked as they are (12.8). The command in a row may be shortened to its first line and an implementation-defined width; the start line of the log has it in full.
- A last line counts the executions by how they ended. A run that executed no command has the first line alone.

Text format (default):

```text
summary: deploy (main.lask) failed with exit code 1 after 12.4s
  #1  #local     make build  3.1s  exit 0
  #2  #node:20   npm test    8.9s  exit 1
  2 commands: 1 succeeded, 1 failed
```

JSON format (with `--log-format json`): one JSON Lines object (12.2) with `timestamp`, `level` (`info` when the run succeeded, `warn` otherwise), `traceId` and a `summary` object, which tells the line apart from the others. `summary` holds `module`, `function` (for `run` and `eval`) or `command` (for `cmd`), `outcome` (`succeeded` / `failed` / `interrupted`), `exitCode`, `durationMs`, and `commands`, an array with one object per execution: `exec`, `env` (the metadata representation of 13.1, as on the start line), `command`, `durationMs`, and `end` — `"exit"` with `code`, `"killed"`, or `null` for an unfinished one, which has no `durationMs`.

```json
{"timestamp":"2026-07-23T10:15:16.540Z","level":"warn","traceId":"...","summary":{"module":"main.lask","function":"deploy","outcome":"failed","exitCode":1,"durationMs":12401,"commands":[{"exec":1,"env":{"$type":"Environment","kind":"local","params":{}},"command":"make build","durationMs":3102,"end":"exit","code":0}]}}
```

### 12.10 Trace Export

`run`, `eval` and `cmd` (11.8) can send the trace of a run to an OpenTelemetry collector, so that a run is seen as a timeline next to the other traces of a system: which functions and commands ran, which of them ran at the same time, and where the time went.

Enabling:

- The export is on when `--otlp-endpoint <url>` is given, or when the standard variable `OTEL_EXPORTER_OTLP_TRACES_ENDPOINT` or `OTEL_EXPORTER_OTLP_ENDPOINT` is set. `--otlp-endpoint` and `OTEL_EXPORTER_OTLP_ENDPOINT` are base endpoints, to which `/v1/traces` is added unless they end with it; `OTEL_EXPORTER_OTLP_TRACES_ENDPOINT` is the traces URL itself.
- `OTEL_SDK_DISABLED=true` or `OTEL_TRACES_EXPORTER=none` turns off an export the variables asked for; `--otlp-endpoint` is not turned off by them.
- `OTEL_EXPORTER_OTLP_TRACES_HEADERS` or `OTEL_EXPORTER_OTLP_HEADERS` (`key=value` pairs separated by commas, values percent-decoded) are sent with every request, `OTEL_SERVICE_NAME` names the service (`lask` by default), and `OTEL_RESOURCE_ATTRIBUTES` adds resource attributes, which is how a CI job attaches its own identifiers to the trace.
- The protocol is OTLP/HTTP with the JSON encoding. A protocol other than `http/json` in `OTEL_EXPORTER_OTLP_TRACES_PROTOCOL` or `OTEL_EXPORTER_OTLP_PROTOCOL` is reported as `W-OBS-EXPORT`, and the spans are sent as JSON.

Spans:

- The run is one trace, whose identifier is the `traceId` of 12.5 when it is 32 lowercase hexadecimal digits, and is otherwise derived from it (in this implementation, the first 16 bytes of its SHA-256), the `traceId` then being kept as the attribute `lask.trace_id`.
- The run itself is the root span, named for the command line (`lask run deploy`, `lask cmd npm`), with `lask.module`, `lask.function` or `lask.command`, and `process.exit.code`. Its parent is the span `TRACEPARENT` names, if any (12.5).
- Each call of a declared function is a span (12.6), named for the function, with `code.function.name`, `code.file.path`, and the argument and result summaries of its events (13.3). Its parent is the call it was made in, or the root span; a computation started by `async` has the call that started it as its parent. Functions the language makes rather than the user names (12.4) are not spans: what they run belongs to the function they are in.
- Each command execution is a span (12.3), named for the first line of its command, with `process.command_line`, `lask.env`, `lask.exec` and `process.exit.code`. Its parent is the call that ran it.
- A span ends in error when its call failed (with the failure's message, and an `exception` event), when its command exited with a non-zero code or was killed, and, for the root span, when the run failed or was interrupted. A failure caught by `try` still ends its call's span in error, as it emits a `FailEvent` (12.6).
- The span identifiers are also on the execution events (13.3) and on the start lines of the command execution log (12.3) in the JSON Lines of 12.2, whether or not the trace is exported, so that one can be read against the other.

Rules:

- Spans are made from the execution events and the command execution log, after masking (12.8): what is exported is what stderr would show.
- A span's end is rounded up to the millisecond. A viewer that finds the logs of a span or a trace by its time range (12.11) has the range in milliseconds, cut down, and would otherwise miss what was written in the last fraction of one: the exit line of a command, or the diagnostic a failed run ends with. Rounding up keeps every span within its parent; a span so appears up to a millisecond longer than it ran.
- Spans are sent as they end, in batches every few seconds and at the end of the run, which waits at most a few seconds for them (5 in this implementation). A span still open when the run ends, such as the call a signal stopped, ends with the run, in error.
- A failure to send is reported once, at the end of the run, as the advisory `W-OBS-EXPORT`, and changes nothing else: neither the exit code nor what is written to stdout. Spans that could not be sent are not sent again.
- The logs of the run are exported alongside (12.11); the end of the run waits for both side by side, not one after the other.
- When the run summary is also written (12.9), the export is finished first, so that the summary stays the last thing on stderr.

### 12.11 Log Export

Along with its trace (12.10), a run can send its logs to an OpenTelemetry collector, each record with the trace and the span it belongs to, so that a span's lines are found from the span and a line's span from the line.

Enabling:

- The export is on when `--otlp-endpoint <url>` is given, or when the standard variable `OTEL_EXPORTER_OTLP_LOGS_ENDPOINT` or `OTEL_EXPORTER_OTLP_ENDPOINT` is set. `--otlp-endpoint` and `OTEL_EXPORTER_OTLP_ENDPOINT` are base endpoints, to which `/v1/logs` is added unless they end with it; `OTEL_EXPORTER_OTLP_LOGS_ENDPOINT` is the logs URL itself. A base endpoint so sends both the trace and the logs; `OTEL_EXPORTER_OTLP_TRACES_ENDPOINT` sends the trace alone, and `OTEL_EXPORTER_OTLP_LOGS_ENDPOINT` the logs alone.
- `OTEL_SDK_DISABLED=true` or `OTEL_LOGS_EXPORTER=none` turns off an export the variables asked for, the second leaving the trace as it is; `--otlp-endpoint` is not turned off by them.
- Headers are read from `OTEL_EXPORTER_OTLP_LOGS_HEADERS` or `OTEL_EXPORTER_OTLP_HEADERS`, and the protocol from `OTEL_EXPORTER_OTLP_LOGS_PROTOCOL` or `OTEL_EXPORTER_OTLP_PROTOCOL`, as for the trace; the service and the resource attributes are the trace's. A protocol warning both read is reported once.
- The export is independent of `--log-format`: what is sent is structured whichever format stderr has.

Records — a record is sent for each of these lines stderr has, with the line's time, its level of 12.2 as the severity (`info`, `warn`, `error`), the trace of 12.10, and a span:

| Line | Body | Severity | Span | Attributes |
|---|---|---|---|---|
| Start line of a command (12.3) | `$ ` and the command | `info` | the command's | `lask.exec`, `lask.env`, `lask.event: "start"` |
| Relayed output line (12.3) | the line | `info` | the command's | `lask.exec`, `log.iostream` (`stdout` or `stderr`) |
| Exit or killed line (12.3) | `exit <code>` or `killed` | as 12.3 gives it | the command's | `lask.exec`, `lask.event`, `process.exit.code` |
| Line of `log` (15.12) | the message | `info` | the call it was written in, or the run's | `lask.module`, and `lask.function` or `lask.command`, the context of 12.2 |
| Diagnostic a failed run ends with (11.3) | the text-format diagnostic, with its stack trace | `error` | the run's | `lask.error.code`, `lask.stage` |
| Advisory at run time, such as `W-ASYNC-UNAWAITED` (14.2) | the text-format advisory | `warn` | the run's | `lask.error.code`, `lask.stage` |

- Execution events (12.6) are not records: they are the spans of 12.10. Neither the run summary (12.9) nor `W-OBS-EXPORT` itself is sent.
- For `cmd` (11.8), the records are the command execution log `cmd` writes: its stdout is not among them, nor a stderr attached to a terminal.

Rules:

- Records are made after masking (12.8): what is exported is what stderr shows.
- Records are sent in batches, when a batch is full (512 records in this implementation) and every few seconds, and at the end of the run, which waits for them at most as long as for the spans (12.10).
- A failure to send is reported once, at the end of the run, as `W-OBS-EXPORT`, and changes nothing else; records that could not be sent are not sent again. A run whose output outpaces the collector holds a bounded number of records unsent (10,000 in this implementation); records beyond it are dropped, and how many is reported in the same advisory.

## 13. Serialization Conventions

This chapter defines the external representation conventions for data values, function values, and events.

### 13.1 Data Values

This section defines the canonical serialization format for data values.

Format profiles:

- `json`: machine-readable canonical JSON format
- `pretty-json`: a pretty-printed format carrying the same information as `json`
- `text`: human-readable format (implementation-defined). However, it must not cause information loss

For `json` / `pretty-json`, the following mapping rules must be satisfied.

- `Number`: maps to a JSON number. One number has one text, however it was computed: an integer is written without a fraction, so `1.5 - 0.5` is written `1`, as `1` is.
- `String`: maps to a JSON string.
- `Bool`: maps to a JSON boolean.
- `Null`: maps to JSON null.
- `Void`: not directly serializable (4.5). When output is required, convert to the tagged metadata `{"$type":"Void"}` (treated equivalently to `FunctionRef` in 13.2).
- `Environment`, `Runnable`: not directly serializable (4.5). When output is required, convert to the tagged metadata `{"$type":"Environment","kind":"<environment kind>","params":{...}}`. `kind` is the environment kind name, and `params` is the normalized parameter set: the image with its image options, and the run options that are set (e.g., `{"$type":"Environment","kind":"docker","params":{"image":"alpine:3.20"}}`). A value with at least one run option set is tagged `"$type":"Runnable"` instead; a runnable with none is its environment (8.8). A session (15.5) is converted as the environment it was started on. Parameters containing secret information are masked according to the rules in Chapter 12.
- `Array<T>`: maps to a JSON array preserving element order.
- `Map<K, T>`: maps to a JSON object. A `String` key is the object's key as it is, and a `Number` key is the text the number is written as (above), so a map from `1` to `"a"` is written `{"1":"a"}`. Reading an object as `Map<Number, T>` accepts exactly these texts (15.8), so a number-keyed map reads back as the map it was written from.
- The keys of an object written from a `Map<K, T>` or a `Record<...>` are in ascending Unicode code point order of their text, in JSON and in every format of 15.8. For a string-keyed map that is the order `keys` and `entries` traverse it in (15.4); a number-keyed map, which they traverse by value, is written in the order of the text, so `10` comes before `2`. The same value is therefore always written as the same text.
- `Record<...>`: maps to a JSON object with field names as keys. An optional field (4.2) that is absent contributes no key at all; one that is present contributes its key, including when its value is null. This is where the difference between an absent key and a null value is written down.

Rules for unions:

- `T1 | T2 | ...` maps according to the serialization rules of the member the value actually is. `String | Null` therefore maps to a JSON string or to JSON null, and nothing records which member was chosen.
- Deserialization does not reconstruct a union: `from_json` / `decode` produce `Any` (15.8), and moving from there to a union is `cast` (15.8) like any other type.

Rules for `Any`:

- `Any` maps according to the serialization rules of the underlying value.
- If the underlying value is `Void` or `Environment`, convert it to the tagged metadata representation; if the underlying value is a function value, convert it to a `FunctionRef` (13.2).

Round-trip rules for tagged metadata:

- `from_json` / `decode` (15.8) do not treat the `$type` field specially, and read tagged metadata as an ordinary object (`Record` or `Map`).
- Therefore, restoring `Void`, `Environment`, or function values from their serialized results (round-trip conversion) is not guaranteed.

Numeric rules:

- `NaN`, `+Infinity`, and `-Infinity` cannot be represented directly in canonical JSON, so by default they are a serialization error.
- If an implementation provides an extended representation, it must be explicitly enabled via a CLI option.

Key and ordering rules:

- `Record<...>` may be output in definition order.
- `Map<K, T>` is written in the key order of the rule above.
- Duplicate identical keys are not permitted.

Character encoding:

- Strings must be input and output as UTF-8.
- Control characters and quotation marks must be escaped according to JSON rules.

### 13.2 Function Values

`Function<T1, T2, ..., R>` is not directly serializable.

Rules:

- Function bodies (code) and closure environments must not be externalized as-is.
- When a function value needs to be output externally, it must be converted to the reference metadata `FunctionRef`.

Minimum fields of `FunctionRef`:

- `$type`: fixed value `"FunctionRef"`
- `module`: defining module identifier
- `name`: function name
- `arity`: number of positional parameters (`m` in 7.5)
- `variadic`: set to `true` if the function has a variadic parameter (6.1). May be omitted if it does not.
- `type`: string representation of the function type (e.g., `Function<String, Number>`)

Example:

```json
{
  "$type": "FunctionRef",
  "module": "app/main.lask",
  "name": "greet",
  "arity": 1,
  "type": "Function<String, String>"
}
```

Rules for anonymous functions and closures:

- For function values without a stable reference name, `name` may be an implementation-generated identifier (e.g., `<lambda@L10C5>`).
- The actual values of closed-over free variables must not be included in `FunctionRef` by default.

### 13.3 Execution Events

```ebnf
ExecutionEvent = CallEvent | ReturnEvent | FailEvent .
CallEvent      = "call" EventCommon .
ReturnEvent    = "return" EventCommon .
FailEvent      = "fail" EventCommon ErrorInfo .
EventCommon    = TraceId FunctionRef ArgumentsSummary ResultSummary Timestamp .
```

Execution events follow the emission rules in 12.6 and must include the following fields in `json` or `pretty-json`.

- `kind`: `call` / `return` / `fail`
- `traceId`: correlation ID for the same execution
- `timestamp`: event time
- `function`: `FunctionRef`
- `args`: argument summary (required for `call`)
- `result`: return value summary (required for `return`)
- `error`: error information (required for `fail`)
- `env`: execution environment summary (environment kind `kind` and normalized parameter summary `params`. For a recipe-form environment (10.2), the Dockerfile path may be included as `dockerfile`)
- `spanId`: the span of the call (12.10), the same on the `call` event and on the `return` or `fail` event that ends it
- `parentSpanId`: the span of the call it was made in, or of the run itself for the call the command line made

Minimum fields of `ErrorInfo`:

- `code`: error code (Chapter 14)
- `message`: human-readable summary
- `detail`: optional details (within a range that can be safely disclosed)

Causal consistency rules:

- For the same function execution, exactly one `return` or `fail` must correspond after the `call`.
- `timestamp` should maintain non-decreasing order within the same trace.
- Child events of asynchronous execution share the same `traceId`. Their `parentSpanId` is the call that started the computation.

Execution events retain at least the following.

- Traceable identifier
- Target function
- Argument summary
- Return value summary
- Error information on failure

Example:

```json
{
  "kind": "fail",
  "traceId": "trc-01J8Y2...",
  "timestamp": "2026-07-11T12:34:56Z",
  "function": {
    "$type": "FunctionRef",
    "module": "ops/deploy.lask",
    "name": "deploy",
    "arity": 1,
    "type": "Function<String, String>"
  },
  "args": {"summary": ["prod"]},
  "env": {"kind": "docker", "params": {"image": "alpine:3.20@sha256:6f3c..."}},
  "error": {
    "code": "E-IO-IMAGE-MISSING",
    "message": "image not materialized: run 'lask sync'",
    "detail": {"timeoutSec": 10}
  }
}
```

## 14. Error System

This chapter defines error classification and the minimum requirements for diagnostic information.

### 14.1 Error Classification

Errors in this specification are classified into the following 4 categories by the stage at which they occur.

- Syntax error: invalidity detected during lexical analysis and parsing
- Static error: invalidity detected during name resolution, type checking, and module resolution
- Runtime error: invalidity occurring during evaluation (division by zero, non-zero command exit, etc.)
- External I/O error: failure at external boundaries such as files, networks, container images, and environment resolution

Classification rules:

- A single error must have exactly one primary classification.
- When there are compound causes, adopt the classification of the first observed root cause.

### 14.2 Error Code Conventions

Error codes take the form `E-<CATEGORY>-<DETAIL>`.

Category list:

- `SYNTAX`: syntax error
- `NAME`: name resolution error
- `TYPE`: type checking error
- `MODULE`: module resolution error
- `RUNTIME`: error during evaluation
- `IO`: external I/O error
- `CLI`: CLI usage error

The category of a code gives its classification (14.1): `SYNTAX` is a syntax error; `NAME`, `TYPE` and `MODULE` are static errors; `RUNTIME` is a runtime error; `IO` is an external I/O error; and `CLI` is a CLI usage error. Its default exit code follows from the classification (14.8). A code whose failure arises at an external boundary is an `IO` code whatever it concerns: a dependency that does not fetch or verify while `sync` or `deps add` fetches it is `E-IO-MODULE-...`, while a dependency the program cannot be resolved against is `E-MODULE-...`.

Naming rules:

- Use only uppercase Latin letters and hyphens.

Codes:

The table below is the complete list of codes. An implementation reports every one of them where this specification says it occurs, and reports no code the table does not have, so that a program reading diagnostics can rely on the table alone. The class of a code follows from its category, and the exit code from its class (14.8); the meaning names the section that defines when the code occurs.

| Code | Class | Exit code | Meaning |
|---|---|---|---|
| `E-SYNTAX-UNEXPECTED-TOKEN` | syntax | `1` | a token the grammar does not allow where it stands (Chapter 3, 6) |
| `E-SYNTAX-CASE-ELSE` | syntax | `1` | a `case` with no arms, with no `else` arm, with more than one, or with one that is not last (6.4) |
| `E-NAME-UNDEFINED` | static | `1` | undefined reference |
| `E-NAME-DUPLICATE` | static | `1` | duplicate definition, a second instance of a class for a type included (4.6) |
| `E-TYPE-MISMATCH` | static | `1` | type mismatch |
| `E-TYPE-ARITY` | static | `1` | function argument count mismatch (shortage or excess of positional arguments; 7.5), or a type argument count that does not match the parameters of a type alias (4.2) |
| `E-TYPE-CALL` | static | `1` | invalid call (calling a non-function value, etc.) |
| `E-TYPE-COMMAND-ENV` | static | `1` | invalid command execution environment type, at a command execution expression or a command declaration (6.6, Chapter 5) |
| `E-TYPE-COMMAND-NOENV` | static | `1` | a command execution expression with no environment specification for which dispatch selects no environment (6.6, 10.9) |
| `E-TYPE-COMMAND-CONFLICT` | static | `1` | one command string selects environments not known to be one (10.9) |
| `E-TYPE-COMMAND-EFFECT` | static | `1` | the environment of a command declaration can reach an effect (Chapter 5) |
| `E-TYPE-COMMAND-NAME` | static | `1` | a command declaration names a program that could never be recognized in a command string (Chapter 5) |
| `E-TYPE-COMMAND-DUPLICATE` | static | `1` | the same command word is declared twice in one module, or both declared and imported, or imported from two declarations (Chapter 5) |
| `E-TYPE-COMMAND-SYNTAX` | static | `1` | a command string is not well formed as POSIX shell syntax (6.6) |
| `E-TYPE-COMMAND-SCHEMA` | static | `1` | the schemas of a command declaration are not static values, name a word the declaration does not have, or are invalid in a way their type cannot express (Chapter 5, Appendix A) |
| `E-TYPE-COMMAND-OPTION` | static | `1` | a command string invokes a program in a way its command schema rules out (Chapter 5, Appendix A) |
| `E-TYPE-ENV-CONSTRUCT` | static | `1` | invalid environment expression or run options (an argument list or run options on `#local`, a positional argument where a name is required, an unknown or duplicate option, a run option in a head's parentheses, an image option given as a run option or not given as a literal, a recipe path escaping the module tree, an `egress` entry that is not one or `egress` given with `network` or `publish`; 6.7, 10.2, 10.3, 10.12, 15.5) |
| `E-TYPE-WITHIN-SPEC` | static | `1` | an invalid access constraint (an unknown or duplicate field, a value that is not a literal or is not one the field takes, a `files` table without `"."`, a path that is not relative to the base directory, a name in `secrets` that is not a secret binding of what the constraint covers, a name in the `secrets` of an access declaration, the name of a type where an access declaration is named, an access declaration that names itself, or a second module constraint; Chapter 5, 10.11) |
| `E-TYPE-WITHIN-EXCEEDED` | static | `1` | what a declaration covered by an access constraint can reach is shown to exceed it (10.11) |
| `E-TYPE-WITHIN-UNPROVEN` | static | `1` | what a declaration covered by an access constraint can reach cannot be determined statically, so it is not shown to stay within it (10.11) |
| `E-TYPE-ACCESS` | static | `1` | invalid accessor (field access on a non-`Record`, unknown field, invalid index type) |
| `E-TYPE-FIELD-DUPLICATE` | static | `1` | duplicate record field name or object literal key (4.2) |
| `E-TYPE-CASE-DUPLICATE` | static | `1` | two literal heads of one `case` expression denote the same value, or two type heads of one `case` expression denote the same type, so the later arm is unreachable (6.4) |
| `E-TYPE-KEYWORD` | static | `1` | invalid keyword argument (unknown name, name-based specification of positional or variadic parameters, duplicate binding, application to a function-typed value; 6.1, 7.5) |
| `E-TYPE-ILLFORMED` | static | `1` | violation of type well-formedness rules (invalid position of `Void`, recursive type alias, a union member that is not a data type, a `case` type head on an `Any` scrutinee that is not a data type, invalid target type of `cast`, a class or an instance outside the forms of 4.6, a class bound on a local function; 4.2, 4.6, 6.4, 15.8) |
| `E-TYPE-SECRET-NON-STRING` | static | `1` | `!!` applied to a binding whose type is not `String` (6.10) |
| `E-TYPE-BOUND` | static | `1` | a type variable instantiated at a type that does not satisfy its bound, at a call, a reference, or a type alias application; or an operand of `==` / `!=`, a `case` scrutinee with value heads, or an interpolation outside the predicate it needs (4.2, 4.4, 4.6, 6.2, 6.4, 6.6) |
| `E-TYPE-INSTANCE` | static | `1` | an instance declaration that leaves a method without a default undefined, is for a type outside its class's superclass, is of a closed class, or is declared in a dependency for a class of another module (4.6) |
| `E-TYPE-REFINEMENT` | static | `1` | a predicate outside the fragment a refinement is written in, a refined method signature or function value, a constant that only computes and breaks a proved refinement (`where`) it is held to, or a crossing of a proved refinement the prover refutes (4.7) |
| `E-TYPE-REFINEMENT-UNPROVEN` | static | `1` | a value that crosses into a type refined with `where` is not proven to satisfy its predicate: the prover neither proves nor refutes it, and gives values at which it breaks when it finds them; the crossing cannot be stated; or the prover gives up at its bound (4.7) |
| `E-MODULE-CYCLE` | static | `1` | module circular dependency |
| `E-MODULE-UNRESOLVED` | static | `1` | unresolvable import (undeclared dependency name, or a declared dependency not present or not verified in the cache; Chapter 5) |
| `E-MODULE-DEEP-IMPORT` | static | `1` | an external import naming a path inside a dependency tree rather than its entry module (Chapter 5) |
| `E-MODULE-LOCK-STALE` | static | `1` | the lock file is missing, incomplete, or inconsistent with the project file (Chapter 5) |
| `E-MODULE-CONFIRM-TARGET` | static | `1` | a `confirm` entry of the project file names a function, a parameter or a value that does not fit the program (Chapter 5) |
| `E-RUNTIME-DIV-BY-ZERO` | runtime | `2`¹ | invalid arithmetic |
| `E-RUNTIME-COMMAND-NONZERO` | runtime | `2`¹ | failure caused by a non-zero exit of a command execution expression (`$`, `$1`, `$2`; 6.6) |
| `E-RUNTIME-ACCESS` | runtime | `2`¹ | index out of range or missing key (8.9), and the failure of a `get_`-family built-in asked for something that is not there (15.1, 15.4, 15.9) |
| `E-RUNTIME-CAST` | runtime | `2`¹ | failure of the runtime type check of `cast` (15.8) |
| `E-RUNTIME-REFINEMENT` | runtime | `2`¹ | a value that breaks the contract of a refined type: a parameter at a call, a result, an annotated value (4.7, 8.3) |
| `E-RUNTIME-VALUE` | runtime | `2`¹ | a built-in function received an argument outside its domain, or was asked for a value its result format cannot represent (15.2, 15.3, 15.4, 15.8, 15.13); an arithmetic result is beyond the range of `Number` (4.1, 6.2); or `runnable` was given a run option for a `local` environment (8.8, 15.5) |
| `E-RUNTIME-REGEX` | runtime | `2`¹ | a malformed regular expression pattern (15.3) |
| `E-RUNTIME-TIMEOUT` | runtime | `2`¹ | the limit of a `timeout` passed before its body finished (15.7). Its `Error` has `code` `124` (8.10). |
| `E-RUNTIME-UNTIL-EXHAUSTED` | runtime | `2`¹ | the delays of an `until` ran out before its condition held (15.7). Its `Error` has `code` `124` (8.10). |
| `E-RUNTIME-SESSION-CLOSED` | runtime | `2`¹ | a command was run with the session of a `with_container` whose body had returned, or was running in it when it did (15.5). |
| `E-RUNTIME-WITHIN-MISSED` | runtime | `2`¹ | a use that static verification let run was not within an access constraint that covers it at run time (10.11): a fault of this implementation. No `catch` block sees it. |
| `E-RUNTIME-INTERRUPTED` | runtime | `2`¹ | a `run` or `eval` was stopped by SIGINT or SIGTERM (11.12). Its `Error` has `code` `128 + n` for the signal `n`. It is an abandonment, not a failure of the program, so no `catch` block sees it. |
| `E-IO-STDIN-READ` | external I/O | `3`¹ | stdin read failure |
| `E-IO-ENV-RESOLVE` | external I/O | `3`¹ | execution environment resolution failure, including a container engine that cannot be reached or cannot run the container (10.4, 10.10) |
| `E-IO-IMAGE-MISSING` | external I/O | `3`¹ | a required container image has not been materialized (10.3) |
| `E-IO-IMAGE-DIGEST` | external I/O | `3`¹ | a pulled image's digest does not match the pinned digest (10.3) |
| `E-IO-COMMAND-MISSING` | external I/O | `3`¹ | a command word declared on a container image names a program the image does not provide, as `sync` probed it (Chapter 5, 11.7) |
| `E-IO-FS` | external I/O | `3`¹ | filesystem access failure (the filesystem functions of 15.11) |
| `E-IO-MODULE-HASH-MISMATCH` | external I/O | `3`¹ | a dependency fetched by `sync` or `deps add` differs from the content hash the lock pins (Chapter 5, 11.5, 11.7) |
| `E-IO-MODULE-REV-MOVED` | external I/O | `3`¹ | a pinned reference now resolves to a different commit (Chapter 5) |
| `E-IO-DATA-DECODE` | external I/O | `3`¹ | failure decoding input data (stdin decoding in 9.4, `from_json`/`decode` in 15.8) |
| `E-IO-SECRET-PROVIDER` | external I/O | `3`¹ | a secret reference names a scheme no store provides (9.8) |
| `E-IO-SECRET-REF` | external I/O | `3`¹ | a malformed secret reference (9.8) |
| `E-IO-SECRET-UNREACHABLE` | external I/O | `3`¹ | the store of a secret reference cannot be reached (9.8) |
| `E-IO-SECRET-AUTH` | external I/O | `3`¹ | the store refuses the credentials of a secret reference (9.8) |
| `E-IO-SECRET-NOT-FOUND` | external I/O | `3`¹ | the store has no secret at the path, version or field a reference names (9.8) |
| `E-CLI-USAGE` | CLI usage | `4` | a command line `lask` does not accept: an unknown command, option or option value, a missing argument, an argument that does not decode to its parameter's type or breaks its refinement (4.7, 11.1-11.3) |
| `E-CLI-NOT-CONFIRMED` | CLI usage | `4` | the confirmation the project file asks for before a function was refused (11.2) |
| `W-ASYNC-UNUSED` | advisory | — | a handle is discarded, or bound to a name nothing refers to, so it is never awaited (6.3). Reported statically, with `stage: "static"`. |
| `W-ASYNC-UNAWAITED` | advisory | — | an asynchronous computation was never awaited, so the execution waited for it at its end (6.3, 8.6); if it failed, the execution fails with its failure. Reported at run time, with `stage: "runtime"`, a `location` for the `async` that started it, and, if it failed, a `failure` object carrying its `code` and `message`. |
| `W-COMMAND-OPTION` | advisory | — | a command string uses an option or subcommand that a command schema which is not closed does not list (Chapter 5, Appendix A). Reported statically, with `stage: "static"`. |
| `W-COMMAND-MISSPELT` | advisory | — | a command word that matches no command word of the module, in a command string whose environment dispatch selects from its other words, lies close to one that does, and is likely that word misspelt (10.9). Reported statically, with `stage: "static"`. |
| `W-SECRET-COMMAND-LINE` | advisory | — | a secret reaches a use in its command string, from which it becomes the arguments of the programs the command runs, or in a run option other than a value of `env`, which is on the engine client's command line (10.11). Reported statically, with `stage: "static"`. |
| `W-REGEX-PATTERN` | advisory | — | a regular expression written as a string literal with no interpolation (15.3) is malformed, and the call will fail whenever it is reached. |
| `W-DOC-PARAM-UNKNOWN` | advisory | — | an `@param` in a documentation comment (3.1) names a parameter the declaration does not have. |
| `W-CLI-PARAM-SHADOWED` | advisory | — | a keyword parameter is named `help`, so it cannot be supplied as `--help` from the CLI (11.6). |
| `W-EXPORT-INCONSISTENT` | advisory | — | one module writes `export` on some of its declarations and leaves it out on others, so an omitted marker may be misread as non-public (5) |
| `W-BOUND-REDUNDANT` | advisory | — | a part of a bound joined with `+` is written twice, or is entailed by another part, so it adds nothing (4.4) |
| `W-REFINEMENT-REFUTED` | advisory | — | a value that crosses into a type refined with `where!!` is shown never to satisfy its predicate, or a constant that only computes breaks it, so the check at run time fails wherever it runs (4.7). Reported statically, with `stage: "static"`. |
| `W-WITHIN-EMPTY` | advisory | — | the terms of the access constraints a declaration is checked against admit no use together, and none of them gives `runs: false` (10.11). Reported statically, with `stage: "static"`. |
| `W-WITHIN-REDUNDANT` | advisory | — | a term of an access constraint is implied by another term the same declaration is checked against, so it adds nothing (10.11). Reported statically, with `stage: "static"`. |
| `W-OBS-EXPORT` | advisory | — | the trace or the logs of the run could not be sent to the collector, in full or in part, or the export is configured in a way this implementation does not support (12.10, 12.11). Reported at run time, with `stage: "runtime"`; the run is otherwise unaffected. |

¹ The default: a runtime or external I/O error carries the `code` of its `Error` value, which a command failure takes from the process (8.10, 14.8).

Advisory codes:

- Codes of the form `W-<CATEGORY>-<DETAIL>` are advisory diagnostics. They report a probable mistake that is not an error, or, for `W-OBS-EXPORT`, an observation that could not be delivered: analysis continues, evaluation is not prevented, and the exit code is unaffected.
- Advisory diagnostics follow the output requirements of 14.3 and additionally carry `severity: "warning"`. A diagnostic without a `severity` field is an error.
- The advisory codes are listed in the table above with the class `advisory`. Each is reported where the section that defines it says, as an error code is.

### 14.3 Minimum Requirements for Diagnostic Information

An implementation must include at least the following when reporting an error.

- `code`: error code
- `message`: human-readable message
- `stage`: `syntax` / `static` / `runtime` / `io` / `cli`
- `traceId`: the identifier of 12.5, when available
- `location`: line and column, or span, where possible. Lines and columns count from 1. A column counts characters (Unicode scalar values): a tab, a wide character such as `字` and a character outside the Basic Multilingual Plane such as `😀` are each one column. `lsp serve` (11.1) gives a position in the UTF-16 code units the Language Server Protocol counts, in which only a character outside the Basic Multilingual Plane differs, as two.

- In text output, a diagnostic writes no control character but a newline and a tab, since what it quotes may come from outside the program and would act on the terminal: a color sequence (`ESC [ ... m`) is left out, a carriage return is written `\r`, or left out before a newline, and any other as `\xNN`. JSON output escapes them as JSON does.

Additional requirements related to types and names:

- For type mismatches, include `expected` and `actual`.
- For name resolution failures, candidates or a summary of the search scope may be included. Candidates are given as follows:
  - The pool is the names of the same kind in scope where the name was written: for an undefined name, the locals, top-level declarations, imported names, builtins and namespaces; for a type, the type names and aliases; for a namespace member or a named import, the target module's public symbols; for a command word, the module's command words; for a keyword argument, the function's keyword parameters; for a record field, the record's fields; for an environment option, the image and run options. On the command line the pool is the entry module's public functions, its command words (`lask cmd`, 11.8), or the function's keyword parameters, each given as the CLI writes it (11.2): `cowsay-hello`, `--dry-run`.
  - Names are compared ignoring case, with `-` and `_` taken as one character. The distance is the edit distance in which inserting, deleting or substituting a character, or transposing two adjacent ones, each count as one edit.
  - A name is a candidate when its distance from the written name is at most max(1, ⌊length / 3⌋), where length is that of the written name. Candidates are sorted by distance, then by name, and at most three are given.
  - In text output, candidates follow the other notes as one more note: `note: did you mean 'hello'?`, or `did you mean 'a', 'b' or 'c'?` for several. In JSON output they are the array `suggestions`, and the notes are the array `notes`; each is present only when not empty.

Additional requirements related to commands:

- The message of a failed command execution is its standard error output (6.6). When that is empty or only whitespace, as for a tool that reports on standard output, the diagnostic's `message` says instead that the command exited with its code and wrote nothing to standard error, and that its output is in the command execution log (12.3). Only the diagnostic changes: the `Error` value a program catches keeps the empty `message`.
- A syntax error in a module where a command string holds a closing bracket that it never opened carries a note naming that command's line: the command ran to the end of its line (6.6) and took the bracket of an enclosing call with it. The note suggests the braced form, which ends before the bracket.

Additional requirements related to reporting several errors:

- Independent errors are all reported; an error that only follows from another is not. A top-level declaration, a type alias, a command declaration and a command import are each checked on their own, and each reports at most its first error.
- A declaration that uses one that failed is still checked when the failed one's annotations give all of its type: a function declaration with its return type and the type of every parameter written (a keyword parameter with a default is typed by it, 6.1), or a value declaration with its type written. A parameter's inferred type (4.3) is known only from a body that checked, so a failed declaration's unannotated parameters give nothing to check against. Otherwise the declaration that uses it reports nothing. Likewise, a type that refers to a failed type alias, and a command string whose command words include one whose declaration or import failed, report nothing.
- A declaration that holds an error of name resolution (7.1-7.3) is not type checked; the declarations that do not are.
- A syntax error is reported for each top-level declaration that has one: parsing resumes at the next token in column 1. A module with a syntax error is not checked further. A lexical error is the only error reported for its module.
- Diagnostics are reported in order of file and position, each once. Text output shows at most 50 errors and then the number left out; JSON output carries every one.

JSON format example:

```json
{
  "code": "E-TYPE-MISMATCH",
  "message": "argument type mismatch",
  "stage": "static",
  "traceId": "trc-01J8Y2...",
  "location": {"line": 12, "column": 8},
  "expected": "Number",
  "actual": "String"
}
```

A name resolution failure with a candidate, in text and in JSON:

```text
main.lask:2:10-2:14: E-NAME-UNDEFINED [static]: undefined name: 'helo'
  note: did you mean 'hello'?
```

```json
{
  "code": "E-NAME-UNDEFINED",
  "message": "undefined name: 'helo'",
  "stage": "static",
  "location": {"line": 2, "column": 10},
  "suggestions": ["hello"]
}
```

### 14.4 Static Errors

Static errors are reported by pre-execution verification (Chapter 7).

Its codes are those of the class static in the table of 14.2.

Rules:

- If there is one or more static errors, evaluation by `run` / `eval` must not be started.
- When multiple errors are detected, analysis may continue as far as possible so that they are reported together.

### 14.5 Runtime Errors

Runtime errors occur during evaluation under the dynamic semantics (Chapter 8).

Its codes are those of the class runtime in the table of 14.2.

Rules:

- Runtime errors propagate from the point of occurrence to enclosing expressions (8.10).
- On failure, a `FailEvent` must be emitted according to the observation rules of Chapter 12.

### 14.6 External I/O Errors

External I/O errors occur at boundaries external to the language.

Its codes are those of the class external I/O in the table of 14.2.

Rules:

- External I/O errors may be reported with retryability information attached, where possible.
- Confidential information (keys, tokens, passwords) must not be included in `detail`.

### 14.7 Recoverability and Propagation Rules

Recoverability:

- `recoverable`: recoverable by retrying, correcting input, or changing configuration
- `non-recoverable`: a failure for which continuing the process is not appropriate

Default classification:

- Syntax and static errors are `recoverable` (assuming source correction)
- Runtime errors are implementation-defined, but `non-recoverable` by default
- External I/O errors are `recoverable` or `non-recoverable` depending on the cause

Propagation rules:

- Expressions containing `do` / collection functions (`map`, `filter`, `reduce`, `for_each`) / `await` follow the failure propagation rules of 8.10.
- Unless explicitly caught by `try` / `catch` (6.9), a failure propagates to the top level, and the process exits with the `code` of the `Error` value (8.10, 11.3).
- The `recoverable` / `non-recoverable` classification is information for diagnostics and operations, and does not affect catchability. Both runtime errors and external I/O errors occurring during evaluation can be caught.

### 14.8 Correspondence to CLI Exit Codes

The CLI follows the exit code contract of 11.3 and maps error classifications as follows.

- Syntax and static errors -> `1`
- Runtime errors -> the `code` of the uncaught `Error` value (default `2`. Command failures pass through the child process's exit code. 8.10)
- External I/O errors -> the `code` of the uncaught `Error` value (default `3`)
- CLI usage errors -> `4`

Rules:

- When multiple classifications exist simultaneously, adopt the exit code of the fatal classification that occurred first.
- With `--log-format json`, an error object corresponding to the exit code must be output to stderr.
- Exit code normalization (values outside 1-255 become `1`) and the handling of exit code overlap follow 11.3.

## 15. Built-in Library

This chapter defines the functions, operators, and environment operations provided by the language implementation by default.

### 15.1 Provision Policy

The built-in library is the set of built-in symbols usable without explicit import.

Policy:

- Referentially transparent pure functions are preferred.
- Functions with external side effects are clearly distinguished by name and contract, and are grouped into sections of their own: command execution (15.5), filesystem access (15.11), diagnostic output (15.12), and nondeterministic generation (15.13). Every other section of this chapter is pure, except for the functions of 15.7 that wait (`retry`, `retry_if`, `until`, `timeout`), which pass time and write to the execution log.
- Access to the filesystem is never implicit. Every function that reads or writes it takes the target `Environment` as a required positional argument (the last one; 15.11), just as `run` does, so the filesystem a program touches is always the one it names.
- There is no overloading: one built-in name has exactly one signature, because a name resolves to a single type scheme (4.4). Where the same operation is wanted for both `String` and `Array<T>`, the array form carries the `_array` suffix (`concat_array`, `contains_array`, `index_of_array`), and where the same operation is wanted for both `Array<T>` and `Map<K, T>`, the map case is written by composing with `keys` / `values` / `entries` rather than by a second function.

Naming of the absent case:

A built-in that looks something up says in its name what it does when the thing is not there. The four shapes are exhaustive, and a new built-in that can come up empty takes one of them.

| Shape | Contract | Result | Members |
| --- | --- | --- | --- |
| `get_…` | Presence is presupposed. Absence is a failure (`E-RUNTIME-ACCESS`). | `T` | `get`, `get_env`, and by the same reading `first`, `last`, `m[k]` |
| `find_…` | A search. Absence is an ordinary result, not a failure. | `T \| Null`, or `-1` where the result is an index | `find`, `find_env`, `find_index` |
| `…_or` | Total. The caller supplies the result for the absent case. | `T` | `get_or`, `get_env_or` |
| `has_…` | Presence alone is asked. | `Bool` | `has_key`, `has_env` |

- `get_` and `find_` differ only in what absence means, so the pair is written as two functions rather than one with a flag: `get_env` is for a variable the task requires, and `find_env` for one it merely accepts.
- A `find_` function that returns a value reports absence as `Null`, which is why it needs a union type (4.2). A `find_` function that returns a position reports it as `-1`: a position is a `Number`, and `-1` is a position no array or string has, so the absent case needs no separate type. `index_of` (15.3) follows the same convention without the prefix, being the string counterpart of `index_of_array`.

Publication rules:

- Symbols of the built-in library are positioned at the lowest level of name resolution (the 5th rank in 7.2). If a user definition declares a symbol with the same name, it may shadow it according to the ordinary name resolution rules.
- This holds for core functions too: syntactic sugar refers to the built-ins directly (7.6), so a user definition of a core function's name changes only the references written in the source. `stdin` is a reserved identifier and cannot be declared or bound (7.2, 9.3).

Typing rules:

- Type variables appearing in the signatures of this chapter (`T`, `U`, etc.) follow the polymorphism rules of 4.4, which a declaration with type parameters (4.2) follows equally. What remains particular to this chapter is the naming of the absent case above. A condition on a type variable is a bound (4.2), written in the signature as a declaration writes it (`sort<T: orderable>: Function<Array<T>, Array<T>>`) and checked by the same rules; a built-in has no condition its signature cannot state.

### 15.2 Numeric Operations

The built-in library provides at least the following functions.

- `add`: `Function<Number, Number, Number>`
- `sub`: `Function<Number, Number, Number>`
- `mul`: `Function<Number, Number, Number>`
- `div`: `Function<Number, Number, Number>`
- `mod`: `Function<Number, Number, Number>`
- `is_integer`: `Function<Number, Bool>`
- `abs`: `Function<Number, Number>`
- `floor`: `Function<Number, Number>`
- `ceil`: `Function<Number, Number>`
- `round`: `Function<Number, Number>`
- `min`: `Function<Number, Number, Number>`
- `max`: `Function<Number, Number, Number>`
- `sum`: `Function<Array<Number>, Number>`
- `pow`: `Function<Number, Number, Number>`
- `sqrt`: `Function<Number, Number>`
- `clamp`: `Function<Number, Number, Number, Number>`

Semantics:

- `add`/`sub`/`mul`/`div` have meaning equivalent to the arithmetic operators `+ - * /` of 6.2.
- If the divisor of `div` is 0, it is `E-RUNTIME-DIV-BY-ZERO`.
- `mod(a, b)` is the remainder of `a` divided by `b` rounded down, `a - b * floor(a / b)`, computed exactly as numbers are (4.1): it is `0` or has the sign of `b`, and its magnitude is below that of `b`. `mod(7, 3)` is `1`, `mod(-7, 3)` is `2`, `mod(7, -3)` is `-2` and `mod(7.5, 2)` is `1.5`. There is no operator for it.
- If the right-hand side of `mod` is 0, it is also `E-RUNTIME-DIV-BY-ZERO`.
- `is_integer(x)` is whether `x` is an integer, that is, whether `floor(x) == x`.
- `floor`/`ceil` are of the number itself, and exact: `floor(2.0000000000000001)` is `2` and `ceil(2.0000000000000001)` is `3`, though the double nearest the argument is `2`.
- `min`/`max` return the smaller and the larger of the two arguments respectively, and return the left argument when they are equal.
- `sum(xs)` adds the elements from left to right. The sum of an empty array is `0`. A partial sum beyond the range of `Number` (4.1) is `E-RUNTIME-VALUE`, as for `add`.
- `round(x)` is the integer nearest `x` itself, a half going to the even one: `round(2.5)` is `2`, `round(3.5)` is `4`, and `round(2.5000000000000001)` is `3`.
- `pow(base, exponent)` raises `base` to `exponent`. Of an integer exponent it is exact, as repeated multiplication gives it (`pow(1.1, 3)` is `1.331`, `pow(2, -3)` is `0.125`), and a negative exponent's power is then divided into `1` as `/` divides (6.2); unless the exact power would have more than 20000 digits, as of a base of many digits to a large exponent. Otherwise, and of any other exponent, it is the power rounded to 34 significant digits, half to even, as `/` rounds a quotient: exact whenever the power has no more digits than that (`pow(16, 0.25)` is `2`, `pow(2, 0.5)` is `1.414213562373095048801688724209698`). The exponent need not be an integer, and `pow(0, 0)` is `1`. A result that is not a real number (for example a negative base with a fractional exponent, or `0` to a negative exponent) is `E-RUNTIME-VALUE`, and a result beyond the range of `Number` (4.1) is `E-RUNTIME-VALUE` as for `mul`.
- `sqrt(x)` is exact when the root is a decimal that ends (`sqrt(0.0625)` is `0.25`), and is otherwise the root rounded to 34 significant digits, half to even (`sqrt(2)` is `1.414213562373095048801688724209698`); it is `pow(x, 0.5)`. A negative `x` is `E-RUNTIME-VALUE`.
- `clamp(value, low, high)` returns `low` when `value < low`, `high` when `value > high`, and `value` otherwise. `low > high` is `E-RUNTIME-VALUE`.

### 15.3 String Operations

The built-in library provides at least the following functions.

- `length`: `Function<String, Number>`
- `concat`: `Function<String, String, String>`
- `trim`: `Function<String, String>`
- `to_lower`: `Function<String, String>`
- `to_upper`: `Function<String, String>`
- `split`: `Function<String, String, Array<String>>`
- `join`: `Function<Array<String>, String, String>`
- `replace`: `Function<String, String, String, String>`
- `contains`: `Function<String, String, Bool>`
- `starts_with`: `Function<String, String, Bool>`
- `ends_with`: `Function<String, String, Bool>`
- `index_of`: `Function<String, String, Number>`
- `substring`: `Function<String, Number, Number, String>`
- `pad_start`: `Function<String, Number, String, String>`
- `pad_end`: `Function<String, Number, String, String>`
- `repeat`: `Function<String, Number, String>`
- `lines`: `Function<String, Array<String>>`
- `to_string<T: stringifiable>`: `Function<T, String>`
- `to_number`: `Function<String, Number>`
- `regex_test`: `Function<String, String, Bool>`
- `regex_full_test`: `Function<String, String, Bool>`
- `regex_match`: `Function<String, String, Array<String>>`
- `regex_replace`: `Function<String, String, String, String>`

Semantics:

- Strings are treated as UTF-8.
- `length` counts Unicode code points: `length("é👍")` is `2`. It counts neither UTF-8 bytes nor user-perceived characters (grapheme clusters). `index_of`, `substring`, `pad_start` and `pad_end` count in the same unit.
- With an empty delimiter, `split(s, "")` splits `s` into its code points, `split("abc", "")` being `["a", "b", "c"]`, and `split("", "")` is `[]`; `join(xs, "")` concatenates the elements with nothing between them.
- `concat` concatenates 2 strings. To concatenate 3 or more, use nested applications of `concat` or `join`.
- String concatenation is done with `concat` (or `join`). `+` is exclusive to `Number`, and applying it to `String` is a type error (6.2).
- `contains(s, needle)` is true when `needle` occurs anywhere in `s`. An empty `needle` is always true.
- `starts_with(s, prefix)` / `ends_with(s, suffix)` test the ends of `s`. An empty argument is always true.
- `index_of(s, needle)` returns the zero-based position of the first occurrence of `needle`, or `-1` when it does not occur. An empty `needle` returns `0`. The absent case is a value and not a failure: the result is a position, and `-1` is a position no string has (15.1). A search that returns the thing found rather than its position reports absence as `Null` instead — see `find` (15.4).
- `substring(s, start, end)` returns the half-open range `[start, end)`. Both endpoints are clamped to `[0, length(s)]`, and an `end` at or before `start` yields the empty string, so `substring` never fails. Non-integer endpoints are truncated toward zero.
- `pad_start(s, width, pad)` / `pad_end(s, width, pad)` prepend or append repetitions of `pad` until the result reaches `width` characters, truncating the last repetition as needed. When `length(s)` is already at least `width`, or `pad` is empty, `s` is returned unchanged.
- `repeat(s, n)` concatenates `n` copies of `s`. `n` is truncated toward zero, and `n <= 0` yields the empty string.
- `lines(s)` splits `s` on `\n` and removes one trailing `\r` from each line, so both LF and CRLF text split identically. A trailing newline does not produce a final empty element, and the empty string yields the empty array. This is the form to use on the `stdout` of a `CommandResult` (6.6).
- `to_string(v)` produces the same text that interpolating `v` into a string would (6.6): a `String` unchanged, a `Number` in the canonical form of 13.1, and a `Bool` as `true` or `false`. A runtime value of any other kind, `Null` included, is `E-RUNTIME-VALUE`; use `to_json` (15.8) for structured values.
- The type of `v` must be stringifiable (6.6), which is the bound of `T`. `to_string` of a `String | Null` is therefore a static error (`E-TYPE-BOUND`), and the union is narrowed with `case` (6.4) first. `Any` is stringifiable and remains accepted, with the runtime check above as its guard.
- `to_number(s)` decodes `s`, ignoring surrounding whitespace, as a number in the JSON number grammar (13.1). Any other text, and a number beyond the range of `Number` (4.1), is `E-IO-DATA-DECODE`. This is the form to use on a number read out of command output, and it replaces going through `from_json` and `cast`.

Regular expressions:

- The pattern argument of `regex_test` / `regex_full_test` / `regex_match` / `regex_replace` is a POSIX extended regular expression (ERE): literal characters, `.`, bracket expressions `[...]` including the named classes `[:digit:]` and the like, the anchors `^` and `$`, alternation `|`, groups `(...)`, and the quantifiers `*`, `+`, `?` and `{m,n}`. In addition, the escapes `\d` `\w` `\s` `\D` `\W` `\S`, which POSIX itself does not have, stand for the classes they conventionally denote; `\d` `\w` `\s` may also appear inside a bracket expression, while their negated forms may not, because a bracket expression has no way to express them.
- A pattern matches anywhere in the string unless anchored. The string is read as lines: `^` matches at its start and after each newline, `$` at its end and before each newline, and `.` and a negated bracket expression `[^...]` do not match a newline. So `regex_test("0\n0.", "^[0-9]+$")` is `true`, its first line matching; to require the whole string to match, use `regex_full_test`.
- Backreferences, lookaround and the lazy `?` quantifier suffix are deliberately not provided: every one of them requires backtracking. Matching is therefore linear in the length of the input whatever the pattern is. An implementation must not extend the syntax with a construct that makes matching super-linear — a task definition runs unattended, and a pattern that backtracked catastrophically would stall the run rather than report a diagnosable error.
- Matching is POSIX leftmost-longest, not leftmost-first: among the matches that start at the earliest position, the longest one is chosen, so `a|ab` matches `ab` in the subject `ab`. Quantifiers are greedy for the same reason, and a pattern that relies on a lazy quantifier is written with a negated class instead — `"([^\"]*)"` in place of `"(.*?)"`.
- `regex_test(s, pattern)` is true when the pattern matches anywhere in `s`.
- `regex_full_test(s, pattern)` is true when the pattern matches the whole of `s`, from its start to its end. It is the form for checking that a string, such as an argument given to a command, follows a rule throughout: `regex_full_test("0\n0", "[0-9]+")` and `regex_full_test("0\n0", "^[0-9]+$")` are `false`, `\n` being no digit. A `^` that begins an alternative and a `$` that ends one are then at the start and the end of `s`, and change nothing.
- `regex_match(s, pattern)` returns, for the leftmost-longest match, an array whose element `0` is the whole matched text and whose element `i` is the text of the `i`-th capture group, with a group that did not participate yielding the empty string. When there is no match it returns the empty array, so a caller tests with `is_empty` (15.4) rather than against a null: a successful match always has at least element `0`, so the empty array cannot be confused with one, and the result type stays `Array<String>`.
- `regex_replace(s, pattern, replacement)` replaces every non-overlapping match from left to right. In `replacement`, `$0` to `$9` stand for the whole match and the capture groups, and `$$` stands for a literal `$`. A match of the empty string advances one character before the next attempt.
- A pattern is normally written as a raw string (3.3), which performs no escape processing: `regex_match(s, '(\\d+)')`. In an interpreted string every backslash of the pattern has to be doubled.
- A malformed pattern is `E-RUNTIME-REGEX`. When the pattern is a string literal containing no interpolation, it is also reported statically as the advisory `W-REGEX-PATTERN` (14.2), since the call is then certain to fail.

### 15.4 Array, Map, and Record Operations

The built-in library provides at least the following functions.

- `map`: `Function<Array<T>, Function<T, U>, Array<U>>`
- `filter`: `Function<Array<T>, Function<T, Bool>, Array<T>>`
- `reduce`: `Function<Array<T>, U, Function<U, T, U>, U>`
- `for_each`: `Function<Array<T>, Function<T, U>, Void>`
- `append`: `Function<Array<T>, T, Array<T>>`
- `concat_array`: `Function<Array<T>, Array<T>, Array<T>>`
- `get<K: keyable, T>`: `Function<Map<K, T>, K, T>`
- `has_key<K: keyable, T>`: `Function<Map<K, T>, K, Bool>`
- `keys<K: keyable, T>`: `Function<Map<K, T>, Array<K>>`
- `values<K: keyable, T>`: `Function<Map<K, T>, Array<T>>`
- `size`: `Function<Array<T>, Number>`
- `is_empty`: `Function<Array<T>, Bool>`
- `first`: `Function<Array<T>, T>`
- `last`: `Function<Array<T>, T>`
- `slice`: `Function<Array<T>, Number, Number, Array<T>>`
- `take`: `Function<Array<T>, Number, Array<T>>`
- `drop`: `Function<Array<T>, Number, Array<T>>`
- `reverse`: `Function<Array<T>, Array<T>>`
- `sort<T: orderable>`: `Function<Array<T>, Array<T>>`
- `sort_by<T, U: orderable>`: `Function<Array<T>, Function<T, U>, Array<T>>`
- `compare<T: orderable>`: `Function<T, T, Number>`
- `contains_array<T: comparable>`: `Function<Array<T>, T, Bool>`
- `index_of_array<T: comparable>`: `Function<Array<T>, T, Number>`
- `find`: `Function<Array<T>, Function<T, Bool>, T | Null>`
- `find_index`: `Function<Array<T>, Function<T, Bool>, Number>`
- `every`: `Function<Array<T>, Function<T, Bool>, Bool>`
- `any`: `Function<Array<T>, Function<T, Bool>, Bool>`
- `flatten`: `Function<Array<Array<T>>, Array<T>>`
- `flat_map`: `Function<Array<T>, Function<T, Array<U>>, Array<U>>`
- `zip`: `Function<Array<T>, Array<U>, Array<Record<first: T, second: U>>>`
- `unique<T: comparable>`: `Function<Array<T>, Array<T>>`
- `range`: `Function<Number, Number, Array<Number>>`
- `enumerate`: `Function<Array<T>, Array<Record<index: Number, value: T>>>`
- `set<K: keyable, T>`: `Function<Map<K, T>, K, T, Map<K, T>>`
- `remove<K: keyable, T>`: `Function<Map<K, T>, K, Map<K, T>>`
- `merge<K: keyable, T>`: `Function<Map<K, T>, Map<K, T>, Map<K, T>>`
- `get_or<K: keyable, T>`: `Function<Map<K, T>, K, T, T>`
- `entries<K: keyable, T>`: `Function<Map<K, T>, Array<Record<key: K, value: T>>>`
- `from_entries<K: keyable, T>`: `Function<Array<Record<key: K, value: T>>, Map<K, T>>`
- `map_values<K: keyable, T, U>`: `Function<Map<K, T>, Function<T, U>, Map<K, U>>`

Semantics:

- `map`/`filter`/`reduce`/`for_each` traverse the input array from left to right (evaluation rules in 8.5).
- `reduce` requires an initial value.
- `for_each` discards each application result and returns `Void`. It is used for iteration whose purpose is side effects.
- `map` and `for_each` are the normalization targets of `for` (6.4). Like every built-in symbol they may be shadowed by a user definition (15.1), which `for` does not see (7.6).
- `get` results in a runtime error (`E-RUNTIME-ACCESS`) when the key is absent. This is the same failure contract as index access `m[k]` (6.8, 8.9), and it is what the `get_` prefix means throughout the library (15.1). To tolerate a missing key, use `get_or`, or check in advance with `has_key`.
- Every function in this section is pure and returns a new value. No built-in mutates the array, map, or record it is given (8.2).

Size and emptiness:

- `size(xs)` is the number of elements, and `is_empty(xs)` is `size(xs) == 0`. Both are array-only: the number of entries in a map is `size(keys(m))` and its emptiness `is_empty(keys(m))`, because the built-in library has no overloading (15.1). The number of characters in a string is `length` (15.3).

Element access:

- `first(xs)` / `last(xs)` return the first and last element. On an empty array both are `E-RUNTIME-ACCESS`, the same failure contract as `xs[0]` (8.9).
- `slice(xs, start, end)` returns the half-open range `[start, end)`, clamping both endpoints to `[0, size(xs)]`, so it never fails. `take(xs, n)` is `slice(xs, 0, n)` and `drop(xs, n)` is `slice(xs, n, size(xs))`; both clamp `n` likewise and never fail.
- `reverse(xs)` returns the elements in the opposite order.

Ordering:

- `sort(xs)` returns the elements in ascending order. The element type is bounded by `orderable`: `Number`, `String`, or a type with an instance of `orderable` (4.6), which it orders by its instance's `compare`. Any other element type is a static error (`E-TYPE-BOUND`). Elements that `compare` puts at `0` keep their input order.
- `sort_by(xs, key)` sorts by the value of `key` applied once to each element, under the same bound on the key type `U`, and is stable: elements with equal keys keep their input order.
- `compare(a, b)`, the method of the class `orderable` (4.6), is negative when `a` comes before `b`, `0` when neither comes first, and positive when `b` does: for `Number` and `String` in the order of `sort`, `-1`, `0` or `1`, and for another type what the `compare` of its instance returns.
- `String` ordering is lexicographic by Unicode code point. The ordering operators `<` `<=` `>` `>=` (6.2) order strings the same way.

Searching:

- `contains_array(xs, v)` and `index_of_array(xs, v)` compare with the structural equality of `==` (6.2), so the element type is bounded by `comparable`; any other element type is a static error (`E-TYPE-BOUND`). `index_of_array` returns `-1` when the value does not occur.
- `find(xs, p)` returns the first element for which `p` is true, or `Null` when there is none. `p` is applied from left to right and no further element is tested once one is true. The result type `T | Null` is a union (4.2), so the caller resolves it with `case` (6.4) before using the element:

  ```lask
  first_flag(args: Array<String>): String = do {
    a = find(args, \(x: String) -> starts_with(x, "--"))
    case (a) {
      Null -> ""
      else -> a
    }
  }
  ```

- `find_index(xs, p)` returns the index of the first element for which `p` is true, or `-1`. It reports a position rather than a value, so the absent case is `-1` and not `Null` (15.1). Use `find` when the element is wanted and `find_index` when the position is.
- A type variable may occur inside a union in any position of a signature (4.4): `find` relies on it in its return type, and a declaration may take `T | Null` as a parameter. One consequence of the canonical form of a union (4.2) is worth noting: searching an `Array<Any>` gives `Any | Null`, which is `Any`, so the absent case is then not distinguishable by type. That is inherent to `Any`, and the answer is the usual one — `cast` the decoded value to a concrete element type before searching it.
- `every(xs, p)` is true when `p` holds for every element, and is true for an empty array. `any(xs, p)` is true when `p` holds for at least one element, and is false for an empty array. Both stop applying `p` at the first element that decides the result.
- The name `all` is not used for `every`, because it is already the asynchronous helper of 15.6.

Reshaping:

- `flatten(xss)` concatenates the inner arrays in order, removing exactly one level of nesting.
- `flat_map(xs, f)` is `flatten(map(xs, f))`, with `f` applied left to right.
- `zip(xs, ys)` pairs elements at equal positions into records `{first: ..., second: ...}`, and truncates to the shorter of the two inputs.
- `unique(xs)` removes later elements equal to an earlier one, keeping the first occurrence and the original order. It compares with `==`, so the element type is bounded by `comparable`, as for `contains_array`.
- `range(start, end)` returns the ascending integers from `start` up to but not including `end`, and the empty array when `end <= start`. Both arguments must be integers; a non-integer is `E-RUNTIME-VALUE`. It is how a `for` expression (6.4) iterates a number of times, since `for` traverses an array and has no numeric form.
- `enumerate(xs)` pairs each element with its zero-based index as records `{index: ..., value: ...}`. It is how a `for` expression iterates with an index available, since the body of `for` receives only the element.

Map operations:

- `set(m, k, v)`, `remove(m, k)`, and `merge(m1, m2)` return new maps and leave their arguments unchanged. `set` replaces the value when the key is already present; `remove` returns the map unchanged when the key is absent; `merge` gives the right operand priority on a key present in both.
- `get_or(m, k, fallback)` returns the value bound to `k`, or `fallback` when the key is absent. It never fails, and it is the form to prefer over testing with `has_key` and then calling `get`, which looks the key up twice.
- `entries(m)` returns one record `{key: ..., value: ...}` per entry, and `from_entries(es)` is its inverse, giving a later element priority on a duplicate key. The two exist so that a map can be traversed with `map` / `filter` / `reduce`, which take arrays.
- `entries` and `keys` traverse in ascending order of the key, the order `sort` puts the keys in: Unicode code point order for `String` keys and numeric order for `Number` keys (4.4). A traversal of a map is therefore deterministic, and `keys(m)` is always `sort(keys(m))`. `values(m)` is `map(entries(m), \(e) -> e.value)` and follows the same order.
- A map keyed by numbers is built with `from_entries` or `set`, since the keys of an object literal are strings (4.3): `from_entries([{key: 404, value: "not found"}, {key: 500, value: "server error"}])` is a `Map<Number, String>`.
- `map_values(m, f)` applies `f` to every value and keeps the keys unchanged.

### 15.5 Command Execution Functions

The built-in library provides at least the following functions.

- `run`: `Function<Runnable, String, CommandResult>`
- `runnable`: `Function<Environment, Runnable>`, with the run options of 10.2 as keyword parameters
- `shell_quote`: `Function<String, String>`
- `with_container`: `Function<Runnable, Function<Runnable, T>, T>`

Contract:

- Follows the rules of 6.6, 8.7, and Chapter 10. `CommandResult` is the built-in type alias defined in 6.6.
- `run` succeeds regardless of the exit code as long as the command completes. The diagnostic code for failures caused by a non-zero exit of the command execution expressions `$`, `$1`, and `$2` (6.6) is `E-RUNTIME-COMMAND-NONZERO`.
- Environment resolution failure is `E-IO-ENV-RESOLVE`.

Runnables:

- `runnable(env, k1 = v1, ...)` returns `env` with the run options given (10.2): how the image runs, never which image it is. Each run option is a keyword parameter defaulting to `null`, and an option given `null` is not set.
- `#head{ k1: v1, ... }` is its sugar (6.7).
- It takes an `Environment` only. A `Runnable` is not one (4.4), so the options of a runnable are given once, where it is made (8.8).
- An image option given to it is a static error (`E-TYPE-ENV-CONSTRUCT`): the image is named by a head, with its image options (6.7).
- A run option for a `local` environment is `E-TYPE-ENV-CONSTRUCT` when the environment is `#local` written as the argument, and `E-RUNTIME-VALUE` when it is reached as a value. `runnable(e)` with no run option is a runnable for any environment.

```lask
python(--image: Environment = #python:3.12.14-alpine3.24, --user: String | Null = null): Runnable =
  runnable(image, user = user, env = { "PYTHONUNBUFFERED": "1" })
```

Quoting:

- `shell_quote(s)` returns a single POSIX shell word that expands to exactly `s`: the value wrapped in single quotes, with every embedded `'` rewritten as `'\''`.
- A hole of a command execution expression is already escaped (6.6), so it needs no `shell_quote`; one there quotes the value twice, and the argument carries literal quotation characters. `shell_quote` is for a command line built as a string, such as one passed to `run` or to `sh -c`:

```lask
upload(env: Runnable, src: String, dst: String): CommandResult =
  run(env, "aws s3 cp #{shell_quote(src)} #{shell_quote(dst)}")
```

- `shell_quote` is a pure function, and is placed here rather than among the string operations of 15.3 because its contract is about command construction. There is no function that marks a hole to be substituted unescaped: that is the raw hole `#!{e}` of 6.6.
- Masking (12.8) matches registered values as exact substrings. Escaping a value rewrites the characters it escapes, so a registered secret is also registered in each form the escaping of 6.6 and `shell_quote` write it (every `'` as `'\''`; every `\`, `"`, `$` and `` ` `` preceded by `\`), and the command line that carries it is masked as well.

Container sessions:

- `with_container(env, body)` evaluates `body(session)` with one container of `env` kept running for the extent of the call, and returns what the body returns, or fails as it fails. `session` is a `Runnable`: a command run with it — by a command execution expression (6.6), by `run`, or by a filesystem function (15.11) — runs in that container rather than in a container of its own.
- It exists so that commands that depend on each other can be written one per line. A container environment starts a container for each command (10.2), so without a session such commands are joined into one command string with `&&`.
- The container is started as the container of a command is: the image the lock pins (10.3, 10.4), the run options of `env` (10.2), the base directory mounted as they say, at `/work` unless `base_mount` moves it (10.5), and an init process unless `init` is `false`. It is started at the call, before the body is evaluated: an image that is not materialized is `E-IO-IMAGE-MISSING`, and an engine that cannot start the container is `E-IO-ENV-RESOLVE`.
- What lasts from one command to the next is the container: its filesystem, including the files outside the mount of the base directory, and the processes a command leaves running in the background. The state of a shell does not: each command is run by a `/bin/sh` of its own, so a `cd` or an `export` ends with its command. Every command starts with the working directory, the user and the variables of the run options of `env` (`workdir`, `user`, `env`; 10.2), which are given once, where the session is opened.
- The container is removed when the body is done: when it returns, when it fails, and when it is abandoned (8.7, 15.7). Its removal stops every process in it.
- The session is closed before its container is removed. A command run with a closed session — by a computation the body started that runs on after it (6.3), or with a session the body returned — fails without running, with the diagnostic code `E-RUNTIME-SESSION-CLOSED`. A command still running in the session when it closes is stopped with the container, and fails the same way. A computation of the body that does not use the session runs on as usual.
- A session ends with the run that opened it, however the run ends: an implementation must not leave its container running once lask has exited, killed or not.
- Given `#local`, or a session that is open, `with_container` evaluates `body(env)`: the host keeps its state already, and a session is one already. A function can therefore take any runnable and open a session on it, and a session can be given to a function that opens one.
- A command in a session is logged with the environment summary of `env` (12.3). The execution log (12.2) records at `info` the start of the session, naming its container and `env`, and the removal of its container.
- A session is serialized as the environment `env` it was started on (13.1).
- This implementation starts the container with a `/bin/sh` that reads its standard input to the end, and holds the other end of that input: closing it ends the container, which is removed then, and lask's exit closes it however lask exits. A command is run with the engine client's `exec` by a `/bin/sh` given the command string on its standard input, as a container's command is (10.2), marked by a variable of its own, `LASK_SESSION_EXEC`, which the processes it starts inherit; an abandoned command is stopped by sending its marked processes the termination request of 8.7.

```lask
// Install a tool outside /work, start a server in the background, and
// test against it: three steps, each on a line of its own.
test_api(): String = with_container(#node:24.21.0-alpine3.24{ workdir: "/work/api" }, \(box) -> do {
  $[box] apk add --no-cache curl
  $[box] npm ci
  $[box] npm start > /tmp/server.log 2>&1 &
  until(backoff_fixed(1, 30), \(r: CommandResult) -> r.code == 0, \() -> do {
    $*[box] curl -fs localhost:3000/health
  })
  $[box] npm test
})
```

- A command execution expression runs to the end of its line (6.6), so the body is written as a `do` block whose closing `})` stands on a line of its own.

### 15.6 Parallel and Asynchronous Helper Functions

The built-in library provides at least the following functions.

- `spawn`: `Function<Function<T>, AsyncHandle<T>>`
- `await`: `Function<AsyncHandle<T>, T>`
- `all`: `Function<Array<AsyncHandle<T>>, Array<T>>`
- `race`: `Function<Array<AsyncHandle<T>>, T>`

Semantics:

- `spawn`/`await` follow the rules of 6.3 and 8.6.
- Because `await` is a reserved word, it can only be applied in the `AwaitExpr` form (`await h`); when passing it as a function value, write `\(h) -> await h` (6.3).
- `all` waits for all handles to complete and returns the result array in input order.
- `race` returns the first result to succeed or fail. The computations of the other handles are cancelled, and a command one of them is running is stopped (8.7). Their `finally` blocks run, and `race` returns once they have ended (8.10).

Failure rules:

- `await` on a handle whose computation failed re-raises that failure unchanged (6.3, 8.6): the same `Error` value, with its code and message, and therefore the same exit code if it goes uncaught (11.3). `all` and `race` do the same with the failure they receive.
- `all` fails as soon as any one of them fails, whichever position it holds in the array, with that failure. The computations of the other handles are cancelled, and a command one of them is running is stopped (8.7), so none is left running after the failure is reported. Their `finally` blocks run before it is (8.10).
- `race` on an empty array is `E-RUNTIME-VALUE`: there is no result to return.
- A computation that is cancelled, by `race`, `all`, `timeout` (15.7) or an interruption (8.7), takes with it every computation it started with `async`, and every one those started, so that none outlives it; their `finally` blocks run before it ends. They are consumed, and none is reported as never awaited (6.3). A computation that ends in any other way, by returning or failing, leaves what it started running.

### 15.7 Error Handling Functions

The built-in library provides at least the following functions.

- `recover`: `Function<Function<T>, Function<Error, T>, T>`
- `fail`: `Function<Error, T>`
- `error`: `Function<Number, String, Error>`

The `Error` type:

- `Error` is the built-in type alias `Record<code: Number, message: String>` (6.9). It must not be overridden by user definitions.

Semantics:

- `recover` / `fail` follow the rules of 6.9 and 8.10. Both are core functions, which `try` refers to whatever those names are bound to in scope (7.6).
- `error(code, message)` is a helper function that constructs an `Error` value equivalent to `{code: code, message: message}`.
- The return type `T` of `fail` is concretized from the context's expected type (4.4).

Failure rules:

- `fail` raises a failure carrying the given `Error` value. If uncaught, the process exits with `code` as the exit code (8.10, 11.3).

Retrying and waiting:

The built-in library also provides at least the following functions.

- `retry`: `Function<Array<Number>, Function<T>, T>`
- `retry_if`: `Function<Array<Number>, Function<Error, Bool>, Function<T>, T>`
- `until`: `Function<Array<Number>, Function<T, Bool>, Function<T>, T>`
- `timeout`: `Function<Number, Function<T>, T>`
- `backoff_fixed`: `Function<Number, Number, Array<Number>>`
- `backoff_linear`: `Function<Number, Number, Number, Array<Number>>`
- `backoff_exponential`: `Function<Number, Number, Number, Array<Number>>`

They are functions rather than syntax, for the same reason `recover` is: the body is passed as a zero-argument function, so they compose as calls do.

```lask
alpine = #alpine:3.22.2

build(): String = $[alpine] echo built

// At most 60 seconds per attempt, and three more attempts after 1, 2 and 4 seconds.
per_attempt(): String = retry(backoff_exponential(1, 2, 3), \() -> timeout(60, \() -> build()))

// At most 300 seconds in all, the waits between attempts included.
in_all(): String = timeout(300, \() -> retry(backoff_fixed(5, 10), \() -> build()))
```

Interval strategies:

- A strategy is an `Array<Number>`: the delay, in seconds, before each further attempt or check. Its length is therefore the bound: `[]` means one attempt and no retry, and a strategy of `n` delays allows `n + 1` attempts. Being ordinary data, a strategy can be written as a literal, built by the functions below, logged, and transformed with the functions of 15.4.
- `backoff_fixed(delay, count)` is `count` delays of `delay`: `backoff_fixed(2, 3)` is `[2, 2, 2]`.
- `backoff_linear(initial, step, count)` is `[initial, initial + step, ...]`, `count` long: `backoff_linear(1, 2, 3)` is `[1, 3, 5]`.
- `backoff_exponential(initial, factor, count)` is `[initial, initial * factor, ...]`, `count` long: `backoff_exponential(1, 2, 4)` is `[1, 2, 4, 8]`.
- A cap is a composition rather than a function: `map(backoff_exponential(1, 2, 8), \(d) -> min(d, 30))`. Jitter, being nondeterministic, is `backoff_jitter` (15.13).
- `delay`, `initial`, `step` and `factor` must be finite and non-negative, and `count` a non-negative integer of at most 1000000. Anything else, or a strategy growing past a representable delay, is `E-RUNTIME-VALUE`. The bound keeps a strategy an array that can be built: a million delays of even one second is more than eleven days of retrying.
- Each delay of `backoff_exponential` is the one before it multiplied by `factor`. A strategy grows past a representable delay only when one of its delays does: `backoff_exponential(0, f, n)` is `n` zeros whatever `f` is.

Evaluation of `retry(delays, body)` and `retry_if(delays, when, body)`:

1. Every element of `delays` must be finite and non-negative, or the call fails with `E-RUNTIME-VALUE` before the first attempt, so that whether a strategy is rejected does not depend on how the attempts go.
2. Evaluate `body()`. If it succeeds, return its value.
3. If it fails, map the failure to an `Error` value `err` (8.10). If no delay remains, or, for `retry_if`, `when(err)` is `false`, re-raise the failure unchanged: the same `Error` value, and therefore the same exit code if it goes uncaught, as `await` does (6.3). `retry` retries any failure.
4. Otherwise wait for the next delay and continue at step 2. Each retry writes one line to the execution log (12.2) naming the attempt, the `code` of the failure, and the delay.
5. A failure of `when` is not caught and propagates, as that of a `recover` handler does.

Nothing distinguishes a command that is safe to repeat from one that is not. Retrying one that is not, such as a deployment that half-succeeded, is the author's decision, and a retry keeps no record of what an earlier attempt changed.

Evaluation of `until(delays, done, body)`:

`retry_if` reacts to a failure, `until` to a value. A resource still being created answers 404, which is an answer rather than an error.

```lask
// The HTTP status of url, without failing on an error status.
status(url: String): CommandResult =
  $*[#local] curl -s -o /dev/null -w '%{http_code}' #{url}

// Poll every 5 seconds, 100 times at most, and give up after 10 minutes in any case.
wait_ready(url: String): CommandResult =
  timeout(600, \() ->
    until(backoff_fixed(5, 100), \(r: CommandResult) -> r.code == 0 && r.stdout == "200", \() -> status(url)))
```

1. Validate `delays` as `retry` does.
2. Evaluate `v = body()`, then `done(v)`. If it is `true`, return `v`. The first check is made at once, without a delay.
3. If it is `false` and a delay remains, wait for it and continue at step 2. Each miss writes one line to the execution log.
4. If it is `false` and no delay remains, fail with the `Error` `{code: 124, message: ...}` and the diagnostic code `E-RUNTIME-UNTIL-EXHAUSTED` (8.10, 14.5). The message states the number of checks and a summary of the last value, masked according to 12.8.
5. A failure of `body` or of `done` is not caught and propagates. Waiting through failures is written explicitly, with `$*` (6.6) or `retry_if`.

Evaluation of `timeout(seconds, body)`:

1. `seconds` must be finite and positive; fractions are allowed. Anything else is `E-RUNTIME-VALUE`.
2. Evaluate `body()`, measuring the time from the call. If it finishes, successfully or not, before `seconds` have passed, its result is the result of the call.
3. Once `seconds` have passed without it finishing, the body is abandoned: the command it is running is stopped (8.7), and every computation it started with `async`, directly or through the computations those started, is cancelled, and its commands stopped. The call then fails with the `Error` `{code: 124, message: "timed out after <seconds>s"}` and the diagnostic code `E-RUNTIME-TIMEOUT` (8.10, 14.5). There is no grace setting and no per-environment default.
4. The failure is raised at the `timeout` call, not inside the body. A `catch` inside the body does not see it, because abandoning the body is not a failure of the body; a `try` around the call sees it. The `finally` blocks of the body, and of the computations it started, do run (8.10), after its commands are stopped and before the call fails, so the call may return later than `seconds` by the time they take. To bound clean-up as well, write a `timeout` around the whole.
5. A computation the body started is cancelled only when the body is abandoned. When the body finishes in time, what it started runs on as usual (6.3).

`timeout` bounds what it is given, so where it is written decides what it bounds. `timeout(30, \() -> await h)` bounds the wait for `h`, and `h` runs on after the limit; `async timeout(30, \() -> work())` bounds `work` itself.

### 15.8 Serialization and Type-Migration Helper Functions

The built-in library provides at least the following functions.

- `to_json`: `Function<Any, String>`
- `from_json`: `Function<String, Any>`
- `encode`: `Function<Any, String, String>`
- `decode`: `Function<String, String, Any>`
- `cast`: `Function<Any, T>`
- `base64_encode`: `Function<String, String>`
- `base64_decode`: `Function<String, String>`
- `sha256`: `Function<String, String>`
- `md5`: `Function<String, String>`

Format arguments:

- The 2nd argument of `encode`/`decode` is a format specification string, and at least `json`, `pretty-json`, `yaml`, `toml`, `csv`, and `dotenv` are accepted.
- `yaml` follows the YAML 1.2 core schema. Decoding maps scalars to values by the same rules the JSON list below gives, and encoding emits a block-style document.
- `toml` decodes a table to an object under the same rule as a JSON object, and decodes a date or time as a `String`, since the language has no date type. A float `inf` or `nan` has no `Number` (4.1), and is `E-IO-DATA-DECODE`. Encoding is defined only when the top-level value is an object.
- `csv` follows RFC 4180 with a header row. Decoding yields an array of objects keyed by the header, in which every value is a `String`; no type is inferred from the text. Encoding takes an array of objects, uses the field set of the first element as the header, and requires every element to carry that same field set with only `String`, `Number`, or `Bool` values.
- `dotenv` decodes `NAME=value` lines to an object whose values are all `String`, ignoring blank lines and lines whose first non-space character is `#`, and stripping one layer of surrounding quotation from a value. Only the first `=` of a line separates the name from the value, so a value may contain further ones. Encoding emits one `NAME=value` line per entry, quoting a value that needs it, and is defined only for string-valued objects.
- `toml` writes a whole number within 64 bits as an integer and any other number as a float, the double nearest it, since TOML holds no other numbers; the other formats write a number as its decimal (13.1).
- A value that the requested format cannot represent is `E-RUNTIME-VALUE`; input that is not well-formed in the requested format is `E-IO-DATA-DECODE`.
- The format argument selects a syntax, not a schema. Every format decodes to the ordinary value kinds of 4.1, and a decoded value is moved to a concrete type with `cast`, exactly as for `json`.
- Every format represents a decoded object the same way `from_json` does: as a record (see the JSON conversion rules below), so that `cast` behaves the same whichever syntax the data arrived in.

JSON conversion rules of `from_json` / `decode`:

- JSON number -> `Number`. A number beyond the range of `Number` (4.1) is `E-IO-DATA-DECODE`, as is one in YAML or TOML.
- JSON string -> `String`
- JSON boolean -> `Bool`
- JSON null -> `Null`
- JSON array -> array value (elements have these rules applied recursively)
- JSON object -> a record, whose fields are the object's keys. An object that has a key more than once, at any depth, is `E-IO-DATA-DECODE` (13.1). `cast` (and a type head of `case`, 6.4) accepts it as a `Map<String, T>` as well as a `Record<...>`, by the rule below, so a program sees no difference between the two, and as a `Map<Number, T>` when every key is the text of a number.
- Tagged metadata representations (objects with a `$type` field) are also not treated specially, and are converted as ordinary objects under the above rules. Restoration of `Void`, `Environment`, and `FunctionRef` is not performed (round-trip rules of 13.1).

Type migration via `cast`:

- `cast(v)` checks at runtime whether the value `v` conforms to the target type `T`, and if it conforms, returns `v` as a value of type `T`. Together with the type dispatch of `case` (6.4), which runs the same check without failing, it is one of the two means of migration from `Any` or from a union to a concrete type (4.4). Use `cast` where any other kind of value is an error, and `case` where the other kinds are to be handled.
- The target type `T` must be uniquely concretized from the expected type at the reference position (4.4) (e.g., `user: Record<name: String> = cast(from_json(stdin))`).
- The target type `T` is limited to data types (`Number`, `String`, `Bool`, `Null`, `Environment`, `Runnable`, `Any`, `Array`/`Map`/`Record` composed of them, and unions of those). A `cast` to a type containing `Void`, `Function`, or `AsyncHandle` is a static error (`E-TYPE-ILLFORMED`). Every well-formed union is a legal target, because 4.2 already restricts a union's members to this same set.
- `cast` is also the way out of a union when only one member is expected and any other is an error: `cast(v)` at target `String` on a `v: String | Null` succeeds when the value is a string and fails with `E-RUNTIME-CAST` when it is null. When the absent case is to be handled rather than rejected, use `case` (6.4), which tests without failing.

Runtime type check rules for `cast`:

- Basic types: the kind of the runtime value matches the target type. An environment value also passes the check for `Runnable`, which it conforms to (4.4).
- `Array<T>`: the value is an array value and every element conforms at runtime to `T`.
- `Map<K, T>`: every value conforms at runtime to `T`, and every key reads as a `K`. For `Map<String, T>` a key reads as itself. For `Map<Number, T>` a number key reads as itself, and a string key, as an object read from text has, reads as the number it is the text of, where it is exactly the text that number is written as (13.1): `"1"`, `"-2.5"` and `"1000000"` read as numbers, and `"01"`, `"1.0"`, `"1e6"`, `" 1"` and `"x"` fail. Since only one text reads as each number, no two keys read as one. A number key never reads as a `String`.
- `Record<...>`: every required field of the target type is present, no key outside its field set is present, and each value conforms at runtime to the corresponding field type. An optional field (4.2) may be absent, and is checked only when present. A missing required key fails, as it always has.
- Record values and map values are mutually acceptable, a map value for a `Record<...>` when its keys are strings. When the structural conditions are satisfied, the value is converted to the target type's representation (record or map), so a decoded object can be used as either.
- `T1 | T2 | ...`: the value conforms when it conforms to some member. Members are tried in the canonical order of 4.2 and the first that matches decides the result, which matters only where two members can accept one value, as `Record<...>` and `Map<K, T>` can by the rule above, and `Map<String, T>` and `Map<Number, T>` can for an empty object.
- Positions of `Any` within the target type pass without checking.
- If the check fails, it is a runtime error (`E-RUNTIME-CAST`). The diagnostics should include the failing position (field path, index).
- The target is a type, and a refinement is not part of it (4.7): `p: Port = cast(v)` casts to `Number`, and the annotation then checks the predicate of `Port`, a value that breaks it failing with `E-RUNTIME-REFINEMENT`.

Encoding and digests:

- `base64_encode(s)` encodes the UTF-8 bytes of `s` in standard base64 with padding (RFC 4648 section 4). `base64_decode(s)` accepts both the standard and the URL-safe alphabet, with or without padding, and is `E-IO-DATA-DECODE` on input that is not valid base64 or that decodes to bytes that are not valid UTF-8.
- `sha256(s)` and `md5(s)` return the digest of the UTF-8 bytes of `s` as lowercase hexadecimal, 64 and 32 characters respectively.
- `md5` is provided only for interoperating with external tools that require it, such as checksum and entity-tag comparison. It must not be used where collision resistance matters; use `sha256`.
- A digest or an encoding of a registered secret (12.8) is a new value that no longer contains the registered one as a substring, and is therefore not masked.

Contract:

- Follows the Serialization Conventions of Chapter 13.
- Invalid JSON is reported as `E-IO-DATA-DECODE`.
- A format argument that is not one of the formats above is `E-IO-DATA-DECODE`, an external I/O error (exit code `3`), whether the call decodes or encodes: the format is a value of the running program, not a part of the command line. A format the command line takes as an option (`--arg-decode`, `--stdout-encode`, 11.2) that is not one it accepts is a usage error instead (`E-CLI-USAGE`, exit code `4`).

### 15.9 Environment Access and Secret Marking Functions

The built-in library provides at least the following functions.

- `get_env`: `Function<String, String>`
- `find_env`: `Function<String, String | Null>`
- `has_env`: `Function<String, Bool>`
- `get_env_or`: `Function<String, String, String>`
- `mark_secret<T: String | Null>`: `Function<T, T>`. `T` is `String`, `String | Null`, or `Null`, which registers nothing; any other type is `E-TYPE-BOUND`.

Semantics:

- `get_env(name)` returns the value of the process environment variable `name`. It presupposes that the variable is set, and a variable that is not set is a runtime error (`E-RUNTIME-ACCESS`) whose diagnostic names the variable (15.1, 14.5). This is the form for a variable the task requires in order to run at all, such as a credential: the failure names what is missing, at the point it is missing, instead of letting an absent value travel on.
- `find_env(name)` returns the value of `name`, or `Null` when it is not set. Its result type is the union `String | Null` (4.2), which the caller resolves with `case` (6.4) — or with `cast` (15.8) when an unset variable is to be treated as an error after all. This is the form for a variable the task merely accepts.
- `has_env(name)` is true when `name` is set in the process environment, including when it is set to the empty string.
- `get_env_or(name, fallback)` returns the value of `name` when it is set, and `fallback` when it is not. It always returns a `String`, so it is the form to prefer wherever a missing variable has a sensible default, and it says at the call site what that default is.
- The four differ only in what an unset variable means — a failure, a `Null`, a `Bool`, or a fallback — and follow the naming rules of 15.1. `find_env` is the only one of them whose result can be absent, and `get_env_or(name, fallback)` is exactly the `case` over `find_env(name)` that returns `fallback` for `Null`.
- All four read the process environment of the Lask process itself. They do not read the variables of an execution `Environment` (10.6); a command reads those through the shell it runs in.
- All four are built-in symbols and may be shadowed by a user definition (15.1). What a function reads from the environment (11.10) is found from the references that resolve to the built-ins, so a user function of one of these names reads nothing.
- A variable holding a secret reference (9.8) is resolved by `get_env`, `find_env` and `get_env_or`, which return the value it names; `has_env` does not resolve it.
- `get_env` does not register what it returns for masking (12.8): reading a value from the environment says nothing about whether it is sensitive. The exception is a value resolved from a secret reference, which is registered (9.8). Bind a credential read this way to a `!!`-marked name (6.10) to have it masked. `find_env` and `get_env_or` behave the same way. `!!` accepts `String | Null` (6.10), so a credential that may be unset can be read with `find_env` and still be masked when present.
- `mark_secret(v)` registers `v` for masking (12.8) and returns `v` unchanged. When `v` is `null`, nothing is registered (6.10).
- `mark_secret` is a core function, the desugaring target of `!!` secret bindings (6.10), which refer to the built-in whatever the name is bound to in scope (7.6). User code may also call it directly to register a value that isn't declared with `!!`; a user definition of the name shadows it there, as any built-in.
- Calling `mark_secret` has no effect on the type of its argument (`String` in, `String` out; `String | Null` in, `String | Null` out) and no effect on control flow: it is not a source of failure.

### 15.10 Path Operations

The built-in library provides at least the following functions.

- `path_join`: `Function<Array<String>, String>`
- `dirname`: `Function<String, String>`
- `basename`: `Function<String, String>`
- `extname`: `Function<String, String>`
- `normalize_path`: `Function<String, String>`
- `is_absolute_path`: `Function<String, Bool>`

Semantics:

- These are pure, lexical operations on strings. They never consult the filesystem, and therefore take no `Environment`: `dirname` of a path that does not exist is still its parent, and `normalize_path` never resolves a symbolic link.
- Paths are POSIX paths, as the host's are (10.2): `/` is the only separator, and no drive letter or backslash is recognized. A path computed on the host therefore still means the same thing inside a container, which is the case these functions exist for (10.8).
- `path_join(parts)` joins the parts with a single `/`, dropping empty parts, and normalizes the result. A part that is absolute discards everything before it. An empty array yields the empty string.
- `dirname(p)` returns everything before the final component: `"a/b/c"` gives `"a/b"`, a path with no separator gives `"."`, and a child of the root, or the root itself, gives `"/"`.
- `basename(p)` returns the final component, ignoring trailing separators: `"a/b/c.txt"` gives `"c.txt"` and `"a/b/"` gives `"b"`.
- `extname(p)` returns the final extension of the final component, including the dot: `"a/b/c.tar.gz"` gives `".gz"`. A final component with no dot, one whose only dot is its first character, or `..`, gives the empty string, so `".env"` gives `""`; one ending in a dot gives `"."`, so `"a."` gives `"."`.
- `normalize_path(p)` collapses repeated separators and resolves `.` and `..` lexically. A leading `/` is preserved, a `..` that would ascend past the root of an absolute path is dropped, and a leading `..` in a relative path is preserved because there is no way to resolve it without touching the filesystem.
- `is_absolute_path(p)` is true when `p` begins with `/`.
- The name `path_join` carries its prefix because `join` is already the string operation of 15.3 and the library has no overloading (15.1).

### 15.11 Filesystem Functions

The built-in library provides at least the following functions.

- `read_file`: `Function<String, Runnable, String>`
- `write_file`: `Function<String, String, Runnable, Void>`
- `file_exists`: `Function<String, Runnable, Bool>`
- `remove_file`: `Function<String, Runnable, Void>`
- `make_dir`: `Function<String, Runnable, Void>`
- `list_dir`: `Function<String, Runnable, Array<String>>`
- `glob`: `Function<String, Runnable, Array<String>>`

The environment argument:

- Every function in this section takes the target `Environment` as its last positional argument, and acts on the filesystem that environment sees: the host's filesystem for `#local`, and the container's filesystem for a container environment. There is no filesystem access that does not name an environment, and there is no default one (10.1) — an unqualified read would otherwise mean the host, which is exactly the silent fall back to the host that this specification rejects for commands (10.1, 10.4).
- The argument is positional and required.
- Command dispatch (10.9) never applies to these functions. Dispatch selects an environment from the program a command string invokes, and these calls contain no command word, so the environment is always written out.
- Relative paths resolve against the working directory of the given environment (10.5).
- Every access is bounded by that environment's permission boundary (10.7). A container environment reaches only what was mounted into it, so a path that exists on the host is not readable through a container environment unless it was mounted there.
- These functions are effectful and are not referentially transparent (15.1). Two reads of the same path in the same environment may differ, and the order of their evaluation within a `do` block is the order they are written in (6.5, 8.4).

Semantics:

- `read_file(path, env)` returns the entire contents of the file decoded as UTF-8. Contents that are not valid UTF-8 are `E-IO-DATA-DECODE`, because the language has no binary value type (4.1); move bytes with a command, or with `base64_encode` (15.8) applied on the side that produces them.
- `write_file(path, contents, env)` creates the file, or truncates it when it already exists, and writes `contents` as UTF-8 with no trailing newline added. It creates no parent directory: a missing parent is `E-IO-FS`, and `make_dir` is how one is created.
- `file_exists(path, env)` is true when a file or a directory exists at the path. It follows symbolic links, and it returns false rather than failing when a component of the path is missing.
- `remove_file(path, env)` removes a file. Removing a path that does not exist succeeds and does nothing, so cleanup needs no prior test; a path that is a directory is `E-IO-FS`. There is deliberately no recursive removal function: a destructive traversal stays an explicit command, where it is visible in the command execution log (12.3).
- `make_dir(path, env)` creates the directory together with every missing parent. An existing directory succeeds and changes nothing; an existing non-directory is `E-IO-FS`.
- `list_dir(path, env)` returns the names of the entries directly inside the directory, not their paths, excluding `.` and `..`. A path that is not a directory is `E-IO-FS`.
- `glob(pattern, env)` returns the paths that match the pattern, expressed relative to the environment's working directory when the pattern is relative. The pattern syntax is `*` for any run of characters within one component, `?` for a single character within one component, `[...]` for a character class, and `**` for any number of components, valid only as a whole component. A pattern that matches nothing returns the empty array and is not a failure. A component beginning with `.` matches only a pattern component that also begins with `.`.
- `list_dir` and `glob` return their results sorted in ascending Unicode code point order, so that a program that reads a directory produces the same result on every machine. Relying on the order a filesystem happens to return entries in is a common source of pipelines that are reproducible only by accident.

Failure rules:

- Environment resolution failure is `E-IO-ENV-RESOLVE`, as it is for `run` (15.5).
- Every failure of the access itself — a missing path, a permission denial, an exhausted disk — is `E-IO-FS`. The diagnostic must identify the path and the environment (14.3).
- The contents of a file must never be placed in a diagnostic. A path is not treated as confidential, but the data at it is.
- These calls emit no command execution log (12.3), because no command is executed. An implementation may record them in the execution log (12.2) with the minimum auditable information: the operation, the path, and the environment summary, mirroring the stance of 10.7 on command execution requests.
- Masking (12.8) applies to logs and diagnostics as it does elsewhere. It does not apply to the contents of a file: writing a registered secret with `write_file` writes it in the clear, which is the correct behavior for a file a later command must read, and a hazard for a file that outlives the run.

### 15.12 Diagnostic Output Functions

The built-in library provides at least the following functions.

- `log`: `Function<String, Void>`

Semantics:

- `log(message)` emits one execution log line (12.2) at the informational level and returns `Void`. Its destination is stderr (9.6).
- The built-in library provides no function that writes to stdout. Stdout carries the evaluation result and nothing else (9.5), and a function that could write to it would break that contract for every caller that consumes a task's output.
- `log` is how a task reports its progress. It needs no execution environment, unlike `$ echo`, which is a command and therefore must name an environment to run in (10.1) — an entire container materialized to print one line.
- Because `run` does not print the evaluation result (9.5, 11.3), `log` is also how an intermediate value is observed during `run`, where `eval` is not what is being used.
- The output is subject to secret masking (12.8): a registered value appearing as a substring of `message` is masked.
- The line format follows 12.2 and is implementation-defined. In the JSON log format the argument appears as the `message` field.
- `log` is effectful and is not referentially transparent (15.1). Its position within a `do` block determines when its line is emitted (6.5, 8.4), and a `log` in a branch that is not taken emits nothing.

### 15.13 Nondeterministic Functions

The built-in library provides at least the following functions.

- `uuid`: `Function<String>`
- `random_string`: `Function<Number, String>`
- `backoff_jitter`: `Function<Array<Number>, Array<Number>>`

Semantics:

- `uuid()` returns a newly generated version 4 UUID in the canonical lowercase hyphenated form of 36 characters.
- `random_string(n)` returns `n` characters drawn uniformly from `0-9` and `a-z`. `n` must be a non-negative integer; anything else is `E-RUNTIME-VALUE`.
- `backoff_jitter(delays)` replaces each delay `d` with a draw from the uniform distribution over `[0, d]` (full jitter), so that clients retrying the same failure do not retry in step (15.7). Every element must be finite and non-negative, or it is `E-RUNTIME-VALUE`. Its draws need not be cryptographically secure.
- `uuid` and `random_string` must draw from a cryptographically secure source of randomness. A generated name is frequently used where a collision would be a failure of the run, and a weak generator makes those collisions correlated across machines.
- All three are nondeterministic: they are the only built-in functions whose result differs between calls with the same arguments without any external input. They are separated into this section for that reason (15.1).
- `uuid` and `random_string` exist for names that must not collide — a generated file written into a directory that a concurrent run also writes to, a temporary resource suffix, an invalidation token. Without them, such a name has to be a constant, and two runs of the same task race for it.
- A generated value must not be treated as a secret merely because it is unpredictable. Use `mark_secret` (15.9) when a value is to be masked.

### 15.14 Error Contract

Functions of the built-in library must be consistent with the Error System of Chapter 14.

Minimum requirements:

- Generate a diagnostic with `code` and `message` on each failure path.
- Attach `location` and `traceId` where possible.
- Maintain determinism, returning the same error code for the same condition.

## 16. Examples

This chapter presents representative examples spanning the whole specification. Each example lists the command and expected behavior, assuming the code is placed in `main.lask` in the execution directory. Since `run` does not output the evaluation result to stdout (11.3), use `eval` to confirm values. Output examples use the default `json` display.

### 16.1 Minimal Program

A minimally structured module example is shown.

```lask
hello() = "hello, lask"
```

This module publishes one zero-argument function `hello`, returning a `String` value.

Command and expected behavior:

```text
$ lask eval hello
"hello, lask"

$ lask run hello
```

- `eval` outputs the evaluation result to stdout and exits with exit code `0`.
- `run` executes the function but does not output the evaluation result to stdout (execution logs go to stderr). It exits with exit code `0`.

### 16.2 Functions with Type Annotations

An example of functions with type annotations and default arguments is shown.

```lask
greet(name: String, --prefix: String = "hello"): String =
  concat(prefix, concat(", ", name))

add(x: Number, y: Number): Number =
  x + y
```

`greet("alice")` returns `"hello, alice"`, and `greet("alice", prefix = "hi")` returns `"hi, alice"`.

Command and expected behavior:

```text
$ lask eval greet alice
"hello, alice"

$ lask eval greet alice --prefix hi
"hi, alice"

$ lask eval add 1 2
3

$ lask run greet alice --prefix hi
```

- `name` is a positional parameter and is bound only by position. Specification by name such as `--name alice` is not possible (a CLI usage error corresponding to `E-TYPE-KEYWORD`).
- `prefix` is a keyword parameter and is bound only by name. When unspecified, it is completed with the default value `"hello"` (7.5).
- The arguments of `add` are bound positionally as `Number` values, with `1` and `2` decoded by the default `--arg-decode auto`.
- The last `run` example executes with the same syntax and binding as `eval`, but the evaluation result is not output to stdout, and it exits with exit code `0`.
- `lask run greet` without the positional parameter `name` is a pre-execution error and the function is not evaluated (CLI usage error; exit code `4`; 11.3).

### 16.3 Higher-Order Functions and Composition

Examples of higher-order functions, the pipe operator, and the composition operator are shown.

```lask
applyTwice(f: Function<Number, Number>, x: Number): Number =
  f(f(x))

inc(x: Number): Number = x + 1
double(x: Number): Number = x * 2

pipeline(n: Number): Number =
  n
  |> inc
  |> double

incThenDouble: Function<Number, Number> =
  inc >> double
```

`pipeline(3)` and `incThenDouble(3)` both return `8`.

Command and expected behavior:

```text
$ lask eval pipeline 3
8

$ lask eval incThenDouble 3
8
```

- `incThenDouble` is a top-level declaration of a function value, and can be invoked from the CLI just like a function declaration. Since this is application of a value of function type, binding is by positional arguments only (7.5).
- `applyTwice` has a parameter of function type, so it cannot be invoked directly from the CLI (no decoding scheme can construct a function value, so it becomes a pre-execution error due to type mismatch). Calling `applyTwice(inc, 3)` from within the language returns `5`.

A declaration that declares type parameters (4.2) is written and used the same way, with the parameters instantiated per call.

```lask
type Opt<A> = A | Null

first_or<T>(xs: Array<T>, fallback: T): T =
  if (is_empty(xs)) { fallback } else { xs[0] }

find_first<T>(xs: Array<T>, p: Function<T, Bool>): Opt<T> = find(xs, p)

shortest(words: Array<String>): String = first_or(sort_by(words, length), "")

flag_of(args: Array<String>): String = do {
  hit = find_first(args, \(a: String) -> starts_with(a, "--"))
  case (hit) {
    Null -> "(none)"
    else -> hit
  }
}
```

```text
$ lask eval first_or '[1,2]' 0
1

$ lask eval first_or '[]' '"none"'
"none"

$ lask eval shortest '["bb","a","ccc"]'
"a"

$ lask eval flag_of '["x","--v","y"]'
"--v"
```

- `first_or` is instantiated at `Number` in the first call and at `String` in the second. Both calls run the same body: within it, `T` is opaque (4.4), which is why the body can return an element or the fallback but cannot compare, order or interpolate one.
- `shortest` and `flag_of` call generic functions without naming a type anywhere: the instantiation comes from the argument types (4.4).
- `lask eval first_or ...` instantiates `T` at `Any` (11.2), which is sound for the same reason: the body only moves the value it is given.
- `Opt<A>` is a parameterised type alias, and `find_first` returns `Opt<T>`, which expands to `T | Null` (4.2).

### 16.4 Arrays, Maps, and Records

Examples of array, map, and record values, and the use of built-in library functions and accessor expressions (6.8) are shown.

```lask
labels(xs: Array<String>): Array<String> =
  map(xs, \(x: String) -> concat("item:", x))

firstLabel(xs: Array<String>): String =
  labels(xs)[0]

user: Record<name: String, age: Number> =
  { name: "alice", age: 20 }

userName(): String = user.name

cfg: Record<env: Environment, retries: Number> =
  { env: #alpine:3.20, retries: 3 }

retryCount(): Number = cfg.retries

envMap: Map<String, String> =
  { "APP_ENV": "prod", "REGION": "ap-northeast-1" }

appEnv(): String = envMap["APP_ENV"]

region(): String =
  get(envMap, "REGION")

statusText: Map<Number, String> =
  from_entries([{key: 404, value: "not found"}, {key: 200, value: "ok"}])

reason(code: Number): String = get_or(statusText, code, "unknown")

codes(): Array<Number> = keys(statusText)
```

Command and expected behavior:

```text
$ lask eval labels '["a", "b"]'
["item:a", "item:b"]

$ lask eval firstLabel '["a", "b"]'
"item:a"

$ lask eval userName
"alice"

$ lask eval retryCount
3

$ lask eval appEnv
"prod"

$ lask eval region
"ap-northeast-1"

$ lask eval reason 404
"not found"

$ lask eval codes
[200, 404]
```

- The argument of `labels` is interpreted as a JSON array by the default `--arg-decode auto` and bound to `Array<String>`.
- `user.name` and `cfg.retries` are record field accesses (`.` is exclusive to `Record`; 6.8). Referencing a nonexistent field is a static error (`E-TYPE-ACCESS`).
- `labels(xs)[0]` is array index access (0-based). An out-of-range index is a runtime error (`E-RUNTIME-ACCESS`; 8.9).
- `envMap["APP_ENV"]` is map index access, and has the same failure contract as `get(envMap, "APP_ENV")` (a missing key is `E-RUNTIME-ACCESS`). `region` performs the same retrieval using the built-in library's `get`.
- `statusText` is keyed by numbers, so it is built with `from_entries` rather than an object literal, whose keys are strings (4.3). `keys` returns its keys in numeric order (15.4), and `get_or` looks one up by a `Number`.
- `user`, `cfg`, `envMap` and `statusText` are value declarations that are not functions, and are not targets of direct invocation from the CLI.

### 16.5 Procedural Notation and Command Execution with Environments

Examples of `do`, `if`, `for`, and `$[env] ...` are shown.

```lask
buildAndTest(env: Environment): String = do {
  buildOut = $[#local] sh -lc "echo local-build"

  testOut = if (length(buildOut) > 0) {
    $[env] sh -lc "echo container-test"
  } else {
    "skip"
  }

  lines = for (x: ["lint", "unit", "e2e"]) {
    concat("phase:", x)
  }

  concat(join(lines, ","), concat(":", trim(testOut)))
}

ci(): String = buildAndTest(#alpine:3.20)
```

Command and expected behavior:

```text
$ lask run ci

$ lask eval ci
"phase:lint,phase:unit,phase:e2e:container-test"
```

- In both cases, `echo local-build` is executed locally, followed by `echo container-test` executed inside the `alpine:3.20` container. `run` does not output the evaluation result, and `eval` outputs the return value to stdout.
- `buildAndTest` has a parameter of type `Environment`, so it is excluded from direct CLI invocation (11.2). It is invoked via a function with the environment fixed, like `ci`.
- If any command exits non-zero, the failure propagates and `lask` exits with that command's exit code (8.10, 11.3).

During execution, a command execution log like the following flows to stderr in real time (12.3):

```text
2026-07-23T10:15:04.101Z [#local:1] $ sh -lc "echo local-build"
2026-07-23T10:15:04.113Z [#local:1] 1| local-build
2026-07-23T10:15:04.114Z [#local:1] exit 0
2026-07-23T10:15:04.360Z [#alpine:3.20:2] $ sh -lc "echo container-test"
2026-07-23T10:15:04.372Z [#alpine:3.20:2] 1| container-test
2026-07-23T10:15:04.373Z [#alpine:3.20:2] exit 0
```

### 16.6 Asynchronous Execution

Corresponding examples of `async` (sugar) and `spawn`/`await` (core functions) are shown.

```lask
fetchA(): String = $[#local] sh -lc "echo A"
fetchB(): String = $[#local] sh -lc "echo B"

mergeAB(): String = do {
  a = async fetchA()
  b = async fetchB()
  concat(trim(await a), trim(await b))
}
```

Semantically, this example normalizes to `spawn(\() -> fetchA())`, `spawn(\() -> fetchB())`, and core function applications `await(...)`.

Command and expected behavior:

```text
$ lask eval mergeAB
"AB"
```

- `fetchA` and `fetchB` are started concurrently by `async`, and both completions are awaited via `await` before concatenation. Regardless of the completion order of the 2 commands, the result is always `"AB"`.
- If either asynchronous task fails, the failure is re-raised at the corresponding `await` (8.6).

### 16.7 CLI Execution Examples

```text
# Type checking
lask check --module app/main.lask

# Local execution (main.lask is the default target. The result is not output to stdout)
lask run hello
lask run --module app/main.lask hello

# Function evaluation (outputs the evaluation result to stdout)
lask eval greet alice

# Execution with keyword arguments (greet(name: String, prefix: String = "hello"))
lask run greet alice --prefix hi

# Fixed-image execution (build specifies $[#alpine:3.20] inside the function)
lask run --module ci/main.lask build

# Execution in a container built from a recipe (provision uses
# #./infra/Dockerfile; images come from the lock file)
lask run --module ops.lask provision

# The environments provision uses, and whether each image is present
lask envs list provision
```

Expected behavior:

- `lask check`: outputs diagnostic results to stdout. Exit code `0` if there are no static errors, `1` if there are.
- `lask run hello`: executes the function and exits with exit code `0` without outputting the evaluation result to stdout.
- `lask eval greet alice`: outputs `"hello, alice"` to stdout (the default `json` display).
- `lask run greet alice --prefix hi`: executes with the positional argument `alice` and the keyword argument `--prefix hi` bound. The evaluation result is not output.
- `build`: executes the build inside a container (the evaluation result is not output). If the container engine cannot be reached, a pre-execution error occurs (`E-IO-ENV-RESOLVE`) and it exits with exit code `3`.
- `provision`: executes commands in a container built from the declared recipe. If the image has not been materialized, an `E-IO-IMAGE-MISSING` diagnostic is output to stderr and it exits with exit code `3`.
- `lask envs list provision`: lists the environments `provision` uses, what the lock resolves each to, and whether each image is on the container engine. Exit code `0` whatever their status (11.4).

### 16.8 Execution Event Example

An event output example on failure involving command execution with environments (`run`) is shown. The following is the `FailEvent` emitted when a required image has not been materialized during execution of `lask run deploy prod`.

```json
{
  "kind": "fail",
  "traceId": "trc-20260711-0001",
  "timestamp": "2026-07-11T12:34:56Z",
  "function": {
    "$type": "FunctionRef",
    "module": "ops/main.lask",
    "name": "deploy",
    "arity": 1,
    "type": "Function<String, String>"
  },
  "args": {"summary": ["prod"]},
  "env": {"kind": "docker", "params": {"image": "alpine:3.20@sha256:6f3c..."}},
  "error": {
    "code": "E-IO-IMAGE-MISSING",
    "message": "image not materialized: run 'lask sync'",
    "detail": {"timeoutSec": 10}
  }
}
```

Expected behavior:

- If this failure is not caught by `try`/`catch`, the failure is mapped to an `Error` value (`code: 3`), and the `lask` process exits with exit code `3`. An `E-IO-IMAGE-MISSING` diagnostic is output to stderr (8.10, 11.3).
- The `FailEvent` is emitted regardless of whether the failure is caught (12.6).

### 16.9 Error Handling and Exit Codes

An example of `try` / `catch` / `finally` and the pass-through of exit codes and standard error is shown.

```lask
release(): String = do {
  out = try {
    $[#local] ./release.sh
  } catch (e) {
    if (e.code == 75) {
      "retry-later"
    } else {
      fail(e)
    }
  } finally {
    $[#local] rm -rf ./tmp
  }
  out
}
```

Command and expected behavior:

```text
$ lask run release
```

- On success, it exits with exit code `0` (the return value is not output to stdout. To confirm the value, use `lask eval release`). The `finally` block ensures `./tmp` has been deleted.
- If `./release.sh` fails with exit code `75`, the failure is caught, `"retry-later"` is returned, and it terminates normally (process exit code `0`).
- Other failures are re-raised by `fail(e)`. If it reaches the top level uncaught, the `lask` process exits with that command's exit code, and `e.message` (the command's standard error output) is output as diagnostics (8.10, 11.3).
- The `finally` block is evaluated exactly once on every path: success, catch, or re-raise.

## Appendix A. Command Schemas

This appendix defines the command schemas a command declaration may give its words (Chapter 5): their types, their validity, and how a command string is checked against them. It is normative. A schema is a lint over command strings: it changes neither the type nor the evaluation of any expression.


- A command declaration may give its words **command schemas** after `schema`: what options and subcommands each program takes, against which the command strings that run it are checked before execution. The expression is checked against the expected type `Map<String, CommandSchema>`, keyed by words of the declaration; a word with no key has no schema. A key that is not one of them is a static error (`E-TYPE-COMMAND-SCHEMA`) where the map is a literal written in the declaration, and is ignored where it comes from a top-level value the declaration refers to: a module may publish the schemas of several words as one map, `schema tools.python.schema`, of which a declaration uses those it declares.
- The types of a schema are built-in type aliases, and must not be overridden by user-defined type aliases or value declarations:

  ```lask fragment
  type CommandOption = Record<
    names: Array<String>,         // "-v", "--verbose", "-run"
    value?: String,               // "none" (the default), "required" or "optional"
    values?: Array<String>,       // the values the option takes, when they are a closed set
    global?: Bool,                // also accepted by every subcommand below (default false)
    stops?: Bool,                 // what follows the option and its value belongs to another program, as after `python -m mod`
    prefix?: Bool,                // the value is written right after the name, in the same word: `-Xmx2g`, `-DNAME=value`, `-Wall`
    description?: String
  >

  type CommandSpec = Record<
    closed?: Bool,                // no option or subcommand exists but those listed (default false)
    style?: String,               // "gnu" or "single-dash"; the parent's when absent, "gnu" at the root
    options?: Array<CommandOption>,
    intermixed?: Bool,            // options may follow positional arguments; default true for gnu, false for single-dash
    stop_at_first_positional?: Bool,  // what follows the first positional argument belongs to another program
    subcommand_optional?: Bool,   // a positional argument that names no subcommand is an argument: `grype alpine:3.20` beside `grype db update`
    abbreviations?: Bool,         // a long option may be shortened to a unique prefix, as getopt_long and optparse allow; the parent's when absent, false at the root
    description?: String
  >

  type CommandSchema = Record<
    root: CommandSpec,
    subcommands?: Map<String, CommandSpec>   // keyed by path: "test", "mod tidy"
  >
  ```

- Subcommands are keyed by their path, the words that select them separated by single spaces, because a type alias cannot refer to itself (4.2). A path of more than one word requires its parent path among the keys.
- A schema must be known without evaluation, as the command words are. The schema expression must be a **static value**: a `null`, number, boolean or string literal without interpolation; an array, map or record literal whose elements are static values; or a reference to a top-level value declaration, in this module or reached through an import, whose right-hand side is a static value and which is not a secret binding (6.10). Anything else — a call, an operator, a conditional — is a static error (`E-TYPE-COMMAND-SCHEMA`). A static value has no effect, so the restriction on the environment of a command declaration (Chapter 5) holds of it as well.
- A binding that holds a schema is annotated with its type (`go_schema: CommandSchema = {...}`). Without the annotation, the record literal infers every field it gives as required (4.3), and that record type does not conform to `CommandSchema` (4.4).
- What the types cannot say is checked where the schema is written, and a violation is `E-TYPE-COMMAND-SCHEMA`: `style` is `"gnu"` or `"single-dash"`; `value` is `"none"`, `"required"` or `"optional"`; an option has at least one name, and each name begins with `-` — or, for an option with `prefix`, with `+` —, is neither `-` nor `--`, and contains no whitespace, `=` or quotation character; no name is given twice within one spec together with the global options of its ancestors; `values` lists at least one value and is not given for an option whose `value` is `"none"`; an option with `prefix` takes a value; a subcommand path is words without whitespace or quotation characters, none beginning with `-`, and its parent path is a key.
- A schema belongs to the declaration: a word imported or re-exported keeps the schema the declaring module gave it.

Checking a command string against a schema:

- The check applies to a command execution expression whose environment is selected by dispatch (10.9), and to each simple command of its shell reading (6.6) whose command word is plainly written (no quotation, escape or expansion, and no `/`) and is a command word of the module whose declaration has the source dispatch selected and gives the word a schema. An expression with an environment specification is not checked: the program it runs may not be the one declared.
- The words after the command word are read in order, assignments and redirections left out:
  1. A word that follows an option requiring a value is its value, whatever it is, provided it expands to one field. If the option lists `values`, a literal value not among them is an error.
  2. An option with `stops` ends the check once it and its value are read: `python -m pytest -k smoke` checks `-m` and its value, and leaves `-k` to pytest.
  3. A word that may expand to other than one field (an unquoted parameter expansion, command substitution or pattern) ends the check. So does any other word that is not literal, except an option whose name and `=` are written literally (`--count=#{n}`), whose name is checked.
  4. `--` ends the check.
  5. A word beginning with `-`, other than `-` alone, is an option. In the `gnu` style `--name` and `--name=value` name a long option — with `abbreviations`, also any prefix of exactly one long name, a prefix of several being ambiguous — and `-abc` the single-letter options `-a`, `-b`, `-c`, where the first that takes a value takes the rest of the word as it. In the `single-dash` style `-name` and `-name=value` name an option, and `--name` names the option of that name if there is one and is otherwise read as `-name`: a program such as java has both `-cp` and `--class-path`. In either style, a word that names no option but begins with the name of an option with `prefix` is that option, the rest of the word its value; of several such names, the longest is taken. In the `gnu` style a word that begins with such a name of more than one letter after its dash is read so before it is read as single-letter options: with `-isystem` declared, `-isystem/usr/include` is `-isystem` with the value `/usr/include`, whether or not `-i` is an option. A word beginning with `+` is read the same way when it begins the name of such an option (`+` for rustup's and cargo's `+nightly`), and is otherwise a positional argument.
  6. Any other word is a positional argument. While no positional argument has been read in the current spec and it has subcommands, it selects the subcommand of that name: the check continues in it, whose options are its own and the global options of its ancestors. With `subcommand_optional`, a word that names no subcommand is a positional argument of the current spec instead of an unknown subcommand. Otherwise, with `stop_at_first_positional`, or when options do not intermix, it ends the check.
- Each of the following is reported, and the check ends at the first:
  - an option the current spec does not have, or a subcommand it does not have, or an abbreviated option that is ambiguous;
  - an option written with `=value` whose `value` is `"none"`;
  - an option whose `value` is `"required"` at the end of the command, unless the shell reading stopped inside it;
  - a literal value not among the option's `values`.
- An unknown option or subcommand, or an ambiguous abbreviation, is a static error (`E-TYPE-COMMAND-OPTION`) when the current spec is `closed`, and otherwise the advisory `W-COMMAND-OPTION` (14.2), since a spec that is not closed does not claim to be complete. The other findings are `E-TYPE-COMMAND-OPTION` whatever the spec says.

```lask
go_schema: CommandSchema = {
  root: { closed: true, style: "single-dash" },
  subcommands: {
    "test": {
      closed: true,
      intermixed: true,
      options: [
        { names: ["-v"], description: "verbose output" },
        { names: ["-run"], value: "required" },
        { names: ["-covermode"], value: "required", values: ["set", "count", "atomic"] }
      ]
    },
    "run": { closed: true, stop_at_first_positional: true },
    "mod": { closed: true },
    "mod tidy": { closed: true, options: [{ names: ["-v"] }] }
  }
}

command { "go", "gofmt" } on #golang:1.25 schema { "go": go_schema }

ok() = $ go test -v -run TestParse ./...
// $ go tset ./...         E-TYPE-COMMAND-OPTION: 'go' has no subcommand 'tset'
// $ go test -run          E-TYPE-COMMAND-OPTION: '-run' requires a value
// $ go test -covermode x  E-TYPE-COMMAND-OPTION: '-covermode' takes one of 'set', 'count', 'atomic'
```
