# Fizz Project AI Instructions

<!--
This file configures AI assistants (Cursor, Claude, etc.) for the Fizz project.
It references agent.md for the substantive library goals and guidelines.
Keep this file focused on AI behavior; put domain knowledge in agent.md.
-->

## Quick Reference

**Project:** Fizz — A Haskell port of the Charmbracelet terminal UI ecosystem  
**Primary Language:** Haskell  
**Key Dependencies:** bytestring-strict-builder, stm, hedgehog

## Required Reading

Before making changes, the AI MUST read:

1. **[agent.md](./agent.md)** — Library goals, architecture, and development guidelines
2. **[.specify/memory/constitution.md](./.specify/memory/constitution.md)** — Project principles (6 core principles)

## Critical Rules

### 1. Faithful Port Behavior

This is a **port** of Charmbracelet Go libraries. Every function MUST:
- Have a `@GoRef` comment linking to the original Go source
- Produce **byte-identical** ANSI escape sequences for equivalent inputs
- Follow Go API semantics while using Haskell idioms

```haskell
-- ✓ CORRECT: Include @GoRef annotation
-- | Create a new spinner with the given style.
--
-- @GoRef bubbles/spinner/spinner.go:New
newSpinner :: SpinnerStyle -> Spinner

-- ✗ WRONG: Missing reference
newSpinner :: SpinnerStyle -> Spinner
```

### 2. Strict ByteString Discipline

- Use `bytestring-strict-builder` for sequence construction
- NO lazy ByteStrings in hot paths
- NO String/Text intermediaries in rendering code
- Direct handle writes preferred when sequences are independent

### 3. Type-Driven Modeling

- Make invalid states unrepresentable
- Color spaces (ANSI/256/TrueColor) are distinct types
- All public functions MUST be total
- Use sum types for exhaustive state enumeration

### 4. Testing Requirements

- Every Go test MUST have a Haskell equivalent
- Include reference comments: `-- Reference: lipgloss/style_test.go:TestStyleRender:42`
- Use Hedgehog for property-based tests
- **Never use `threadDelay` in tests** — use STM/MVar coordination

### 5. Haskell Style (project-specific)

- **No list comprehensions** — use `do` blocks or higher-order functions
- Prefer datatype-specific functions over `toList`/`fromList`
- Comment lens expressions if they're at all complicated
- Use MTL-style or effect systems per codebase conventions

## Module Correspondence

| Go Library | Fizz Module | Notes |
|------------|------------|-------|
| bubbletea | `Fizz.Tea` | Elm Architecture runtime |
| lipgloss | `Fizz.Style` | Styling DSL |
| bubbles/* | `Fizz.Bubbles.*` | UI components |
| harmonica | `Fizz.Anim` | Animation primitives |
| huh | `Fizz.Form` | Interactive forms |
| glamour | `Fizz.Markdown` | Markdown rendering |

## File Locations

- **Source:** `src/Fizz/`
- **Tests:** `test/`
- **Examples:** `examples/`
- **Specs:** `.specify/specs/`
- **Constitution:** `.specify/memory/constitution.md`

## Common Commands

```bash
# Build
cabal build

# Test
cabal test

# Run specific example
cabal run fizz-example-spinner

# REPL
cabal repl fizz
```

## When Uncertain

1. Check the Go source using the `@GoRef` pattern
2. Read `agent.md` for architectural context
3. Look at existing similar code in the codebase
4. Verify byte output matches Go for ANSI sequences
