# Fizz 🫧

A faithful Haskell port of the [Charmbracelet](https://charm.sh) terminal UI ecosystem.

## Overview

Fizz brings the ergonomics of the Charmbracelet Go libraries to Haskell, providing a comprehensive toolkit for building rich terminal user interfaces.

| Go Library | Fizz Module | Description |
|------------|------------|-------------|
| [bubbletea](https://github.com/charmbracelet/bubbletea) | `Fizz.Tea` | Elm Architecture TUI framework |
| [bubbles](https://github.com/charmbracelet/bubbles) | `Fizz.Bubbles.*` | Reusable TUI components |
| [lipgloss](https://github.com/charmbracelet/lipgloss) | `Fizz.Style` | Terminal styling DSL |
| [harmonica](https://github.com/charmbracelet/harmonica) | `Fizz.Anim` | Animation primitives |
| [huh](https://github.com/charmbracelet/huh) | `Fizz.Form` | Interactive forms |
| [glamour](https://github.com/charmbracelet/glamour) | `Fizz.Markdown` | Markdown rendering |

## Installation

```yaml
# In your package.yaml
dependencies:
  - fizz
```

## Quick Start

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Fizz.Tea
import Fizz.Style

-- Define your model
data Model = Model { count :: Int }

-- Define messages
data Msg = Increment | Decrement | Quit

-- Initialize
init :: (Model, Cmd Msg)
init = (Model 0, none)

-- Update
update :: Msg -> Model -> (Model, Cmd Msg)
update msg model = case msg of
  Increment -> (model { count = count model + 1 }, none)
  Decrement -> (model { count = count model - 1 }, none)
  Quit      -> (model, quit)

-- View
view :: Model -> ByteString
view model = render $
  bold <> foreground magenta $
    "Count: " <> show (count model)

-- Run
main :: IO ()
main = do
  _ <- runProgram defaultOptions init update view
  pure ()
```

## Design Principles

1. **Faithful API Correspondence** — Semantic equivalence with Go originals
2. **Strict ByteString Discipline** — Efficient rendering via `bytestring-strict-builder`
3. **Type-Driven Domain Modeling** — Invalid states are unrepresentable
4. **Comprehensive Test Correspondence** — Tests ported from Go with byte-exact verification
5. **Composable Architecture** — No global state, pure functional composition
6. **Observable Performance** — Benchmarked hot paths, CI-enforced budgets

## Module Structure

```
Fizz
├── Sequence      -- ANSI escape sequence building
├── Terminal      -- Terminal detection and control
├── Input         -- Keyboard/mouse event parsing
├── Tea           -- Elm Architecture runtime
├── Style         -- Declarative styling
├── Anim          -- Animation primitives
├── Bubbles
│   ├── Spinner   -- Loading spinners
│   ├── TextInput -- Text input field
│   ├── Viewport  -- Scrollable content
│   ├── List      -- Selectable lists
│   ├── Progress  -- Progress bars
│   └── ...
├── Form          -- Form builder
└── Markdown      -- Markdown rendering
```

## Contributing

See `.specify/memory/constitution.md` for project principles and governance.

## License

BSD-3-Clause
