# Haskell Environment Interpreter

A small expression interpreter in Haskell that evaluates programs using a lexical environment.  
Shows variable binding, scopes, and closures with a clean recursive evaluator.

## Features
- Immutable **Env** mapping identifiers to values
- **Lexical scope** with nested environments
- **Closures** capturing their defining environment
- Arithmetic and boolean expressions
- Conditionals and `let`-style bindings
- Total, pure functions (no mutable state)

## Build & Run
```bash
stack build
stack run