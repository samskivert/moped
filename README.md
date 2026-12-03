# Moped

![Travis build status](https://travis-ci.org/samskivert/moped.svg?branch=master)

Moped (my own private editor) is a modern programmer's editor, written in Scala 3. It is derived
from the [Scaled] project, which I created and used for many years. Both Moped and Scaled aim to be
hackable, an editor that does exactly what you want because you can change any part of the code any
time. But Moped acknowledges a reality that I optimistically ignored with Scaled, which is that
this editor will only ever have a user base of one, and it optimizes for that.

Thus Moped aims for maximum simplicity. No dynamically loaded modules, maintained in separate git
repositories and integrated via a custom project build system. No custom collections library
designed to be usable by other JVM languages besides Scala. Just a single simple editor project
that does exactly what I need in the easiest to maintain way.

It will be ironic if this project gains traction with a larger user base than Scaled did, but I
won't hold my breath. Scaled has been a great editor for me for the last eight years, Moped can be
a great editor for me for the next eight years.

Another simplification that Moped leverages is the growing popularity of [LSP]. Instead of defining
its own mechanism for language intelligence which was later adapted to work with LSP, Moped is
designed to use LSP from the start.

## Try it

Moped uses git submodules to vendor a couple of tree-sitter grammars (see the tree-sitter note
below), so after cloning you'll need to fetch those first:

```
git submodule update --init
```

Moped is built with [SBT]. You can build and package it by running:

```
sbt stage
```

Which will create a distribution in `target/out/jvm/scala-3.X.Y/moped/universal/stage`.

You can run it from there via the `bin/moped` or `bin/moped.bat` files, optionally passing the names
of files to open. Or you can run it and open files via the usual Emacs `C-x C-f`.

### tree-sitter note

Moped uses [tree-sitter-ng](https://github.com/bonede/tree-sitter-ng) for some of its language
modes. Most grammars (e.g. Python) come as prebuilt Java artifacts pulled in as normal `sbt`
dependencies, but a few (Swift, Prisma, MoonBit) aren't published that way, so they're vendored as
git submodules under `native/` and compiled from source as part of the `sbt` build
(`sbt compile`/`sbt stage` will do this automatically). That compilation step requires a C
compiler, plus `tree-sitter-cli` (e.g. `brew install tree-sitter-cli` on macOS) for grammars like
Swift that don't check in their generated parser, in addition to the `git submodule update --init`
above.

## Using Moped

For the multiple decades before I used Scaled or Moped, I used Emacs. So Moped's "UI" follows
Emacs: most of the basic editing key bindings are the same. It has a status line and `M-x` is used
to access commands.

At any time, you can invoke `M-x describe-mode` (or `C-h m`) to see all of the key bindings and
config vars for the the active major and minor modes. You can cross-reference that with the
[Emacs reference card] to see basic editing commands organized more usefully than alphabetic order.

## Development

As mentioned above, Moped is built with [SBT]. While developing you can run the in-development
editor from within SBT and pass the name of a file to edit. To run Moped on its own source, try
something like:

```
sbt run src/main/scala/impl/Moped.scala
```

There's not much documentation on the editor internals, but you can start by looking at the
implementation of a major mode. `src/main/scala/major/EditingMode.scala` shows how most of the
basic editing commands are implemented as manipulations of the internal `Buffer` data structure.

`src/main/scala/major/ScalaMode.scala` shows the Scala language support, which uses `Grammar` (an
implementation of TextMate's grammars) for syntax highlighting, `Commenter` to handle some common
code comment manipulations, `Indenter` which provides a framework for handling code indentation,
and a few other bits and bobs.

Moped integrates with Language Servers. A few project types are detected automatically, and Moped
starts the appropriate language server when you open a source file in such a project (the server
command must be on your `PATH`):

| Language   | Detected by                  | Server                                    |
|------------|------------------------------|-------------------------------------------|
| Scala      | `.bloop` directory           | `metals`                                  |
| TypeScript | `tsconfig.json`              | `typescript-language-server`              |
| Swift      | `Package.swift`              | `sourcekit-lsp` (via `xcrun`)             |
| Dart       | `pubspec.yaml`               | the Dart SDK's analysis server            |
| MoonBit    | `moon.mod` / `moon.mod.json` | `moon-lsp` (also found in `~/.moon/bin`)  |
| Java       | Eclipse `.project` file      | Eclipse JDT LS                            |

For Moped itself, install [Metals] so that `metals` is on your `PATH` (e.g. `cs install metals`
using [Coursier]), then run `sbt bloopInstall` in the root project directory to generate the
`.bloop` directory. After that, opening any Scala file in the project starts Metals and all of the
`lang-mode` fns should work.

For other project types, you can create a `.langserver` file in the root directory of your project
that says which file suffixes it applies to and how to start the language server, for example:

```
suff: rs
serverCmd: rust-analyzer
```

Additional `serverArg: ...` lines supply arguments to the server command, and `serverPort: ...`
can be used for servers that Moped should connect to over a WebSocket on that port instead of
via stdio.

## License

Moped is released under the New BSD License. The most recent version of the code is available at
https://github.com/samskivert/moped

[Scaled]: https://github.com/scaled/scaled
[LSP]: https://langserver.org/
[Emacs reference card]: http://www.gnu.org/software/emacs/refcards/pdf/refcard.pdf
[SBT]: https://www.scala-sbt.org/
[Metals]: https://scalameta.org/metals/
[Coursier]: https://get-coursier.io/
