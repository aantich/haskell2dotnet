# Test Programs — Compiler Development Targets

55 Haskell source files across 10 multi-file projects of increasing complexity.
Each level introduces new language features the compiler must support.
All programs type-check with GHC 9.6.7 (verified).

## Levels

| # | Name | Files | Modules | Key Features Needed |
|---|------|-------|---------|-------------------|
| 01 | Hello World | 1 | 1 | IO, String, `putStrLn`, `show`, `(++)` |
| 02 | Calculator | 6 | 6 | Multi-module, `Data.Map`, `IORef`, `Either` error handling, lexer/parser, `reads` |
| 03 | Shapes | 5 | 5 | Records, `Data.Array`, `Double` math, `zipWith`, `cycle`, higher-order folds |
| 04 | Collections | 6 | 6 | Typeclass hierarchy, `newtype`, BST, generics, `Ord` constraints, `UndecidableInstances` |
| 05 | Text Adventure | 5 | 5 | `Data.Map`, ADTs for game state, `Data.Char`, `Data.List`, string processing |
| 06 | CSV Tool | 4 | 4 | Stateful parsing, SQL-like ops (select/filter/sort/group/join), `Data.List` |
| 07 | JSON Library | 6 | 6 | Monadic parser (`Functor`/`Applicative`/`Monad` instances), escape sequences, DSL builder, transform/query |
| 08 | MiniML | 7 | 7 | Language interpreter, recursive closures, pattern matching, operator precedence parser, `VRecClosure` |
| 09 | Database | 7 | 7 | SQL parser, query executor, aggregation, joins, table formatter, `Data.Map` heavy |
| 10 | Web App | 8 | 8 | HTTP framework, routing with path params, middleware chain, template engine, JSON encoder |

## Module Structure

```
02-calculator/          06-csv-tool/            09-database/
  Calc/Types.hs           CSV/Types.hs            DB/Types.hs
  Calc/Eval.hs            CSV/Parser.hs           DB/Engine.hs
  Calc/Pretty.hs          CSV/Query/Operations.hs DB/Format.hs
  Calc/Parser/Lexer.hs    Main.hs                 DB/Query/Expr.hs
  Calc/Parser/Parser.hs                           DB/Query/Execute.hs
  Main.hs               07-json-lib/              DB/Query/Parser.hs
                           JSON/Types.hs           Main.hs
03-shapes/                JSON/Parser.hs
  Geometry/Vec2.hs        JSON/Pretty.hs        10-web-app/
  Geometry/Shape.hs       JSON/Builder.hs         Web/Types.hs
  Geometry/Transform.hs   JSON/Transform.hs       Web/Router.hs
  Render/Ascii.hs         Main.hs                 Web/Middleware.hs
  Main.hs                                         Web/Template.hs
                        08-miniml/                Web/Response.hs
04-collections/           Lang/Syntax.hs          Web/App.hs
  Collections/Class.hs    Lang/Lexer.hs           Web/Json.hs
  Collections/Stack.hs    Lang/Parser.hs          Main.hs
  Collections/Queue.hs    Lang/Env.hs
  Collections/SortedSet.hs Lang/Eval.hs
  Collections/Internal/BST.hs Lang/Pretty.hs
  Main.hs                 Main.hs

05-text-adventure/
  Game/World/Types.hs
  Game/World/Builder.hs
  Game/Engine/Commands.hs
  Game/Engine/Runner.hs
  Main.hs
```

## What Each Level Tests

- **01**: Minimal Prelude IO
- **02-03**: Multi-module imports, qualified imports, `Data.Map`, records, numeric operations
- **04**: Typeclass definitions + instances, class hierarchy, default methods, constrained instances
- **05-06**: String-heavy processing, complex ADTs, stateful algorithms
- **07**: Custom Monad instances, monadic do-notation for non-IO monads, DSL design
- **08**: Mutually recursive evaluation, closures captured in data, complex pattern matching
- **09-10**: Full application architecture — parsers, engines, formatters, middleware patterns

## Running with GHC (to get expected output)

```bash
# Any project:
stack ghc -- -O0 -itest-programs/NN-name test-programs/NN-name/Main.hs -o /tmp/testNN && /tmp/testNN

# Examples:
stack ghc -- -O0 -itest-programs/02-calculator test-programs/02-calculator/Main.hs -o /tmp/test02 && /tmp/test02
stack ghc -- -O0 -itest-programs/08-miniml test-programs/08-miniml/Main.hs -o /tmp/test08 && /tmp/test08
```
