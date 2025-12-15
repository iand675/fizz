# Fizz Library Development Guide

<!--
This file contains the substantive goals, architecture, and guidelines for the Fizz library.
It's referenced by claude.md and should be read by any AI or developer working on the project.

Last updated: 2025-12-15
-->

## What is Fizz?

Fizz is a **faithful Haskell port** of the [Charmbracelet](https://charm.sh) terminal UI ecosystem. It brings the ergonomics of these beloved Go libraries to Haskell:

| Go Library | Fizz Module | Purpose |
|------------|------------|---------|
| [bubbletea](https://github.com/charmbracelet/bubbletea) | `Fizz.Tea` | Elm Architecture TUI framework |
| [lipgloss](https://github.com/charmbracelet/lipgloss) | `Fizz.Style` | Declarative terminal styling |
| [bubbles](https://github.com/charmbracelet/bubbles) | `Fizz.Bubbles.*` | Reusable UI components |
| [harmonica](https://github.com/charmbracelet/harmonica) | `Fizz.Anim` | Spring physics & easing |
| [huh](https://github.com/charmbracelet/huh) | `Fizz.Form` | Interactive form builder |
| [glamour](https://github.com/charmbracelet/glamour) | `Fizz.Markdown` | Markdown rendering |

## Design Philosophy

### 1. Faithful, Not Identical

We port **functionality and API semantics**, not syntax. Go and Haskell have different idioms:

```go
// Go (lipgloss)
style := lipgloss.NewStyle().Bold(true).Foreground(lipgloss.Color("205"))
```

```haskell
-- Haskell (Fizz.Style)
-- Uses Semigroup composition instead of method chaining
style = bold <> foreground (color 205)
```

The rendered output MUST be byte-identical. The API should feel natural in its target language.


### 2. Type Safety Over Runtime Checks

Haskell's type system is our primary advantage. Use it aggressively:

```haskell
-- ✓ GOOD: Distinct types for color spaces prevent misuse
data ANSIColor = Black | Red | Green | Yellow | Blue | Magenta | Cyan | White
data Color256 = Color256 !Word8
data TrueColor = TrueColor !Word8 !Word8 !Word8

-- The compiler prevents mixing color types inappropriately
-- Conversion functions are explicit: ansiToColor256 :: ANSIColor -> Color256

-- ✗ BAD: Everything is just Int
type Color = Int  -- Is this ANSI? 256? RGB packed?
```

### 3. Performance is Non-Negotiable

Terminal rendering is latency-sensitive. Users notice 16ms delays.

**Hot path rules:**
- Strict ByteStrings only (`bytestring-strict-builder`)
- No lazy evaluation where it could cause space leaks
- No String/Text conversion in rendering loops
- Benchmark all rendering code with Criterion

```haskell
-- ✓ GOOD: Direct ByteString building
renderStyle :: Style -> ByteString -> ByteString
renderStyle s content = SB.builderBytes $
  SB.byteString sgr <> SB.byteString content <> SB.byteString reset

-- ✗ BAD: String intermediary
renderStyle s content = encodeUtf8 $ T.pack $ showSGR s ++ T.unpack (decodeUtf8 content)
```

### 4. Composability is Everything

Components compose without hidden dependencies:

```haskell
-- Styles compose via Semigroup
myStyle = bold <> foreground red <> border roundedBorder

-- Commands compose via Monoid
myCmd = batch [saveFile, notifyUser, logEvent]

-- Views compose via standard ByteString operations
myView model = header model <> "\n" <> body model <> "\n" <> footer model
```

No global state. No implicit configuration. Pure functions where possible.

---

## Architecture Overview

```
┌─────────────────────────────────────────────────────────────────┐
│                        Application Layer                         │
│    User applications, hex-glow executable, examples              │
├─────────────────────────────────────────────────────────────────┤
│                      High-Level Components                       │
│  Hex.Form (huh)    Hex.Markdown (glamour)    Hex.Bubbles.*      │
├─────────────────────────────────────────────────────────────────┤
│                         Core Framework                           │
│  Hex.Tea (runtime)    Hex.Style (styling)    Hex.Anim           │
├─────────────────────────────────────────────────────────────────┤
│                       Foundation Layer                           │
│  Hex.Terminal (detection)  Hex.Input (parsing)  Hex.Sequence    │
└─────────────────────────────────────────────────────────────────┘
```

### Foundation Layer

**`Fizz.Sequence`** — ANSI escape sequence builders
- CSI (Control Sequence Introducer) building
- SGR (Select Graphic Rendition) codes
- Cursor movement, screen control
- All builders produce strict ByteStrings

**`Fizz.Terminal`** — Terminal detection and control
- TTY detection (`isTTY`)
- Terminal size queries (`getTerminalSize`)
- Raw mode handling
- Color profile detection (ANSI, 256, TrueColor)

**`Fizz.Input`** — Event parsing
- Keyboard event parsing from raw bytes
- Mouse event parsing (SGR, X10 modes)
- Paste bracket mode support
- Resize signal handling

### Core Framework

**`Fizz.Tea`** — The Elm Architecture runtime
- Model-Update-View pattern
- Commands (`Cmd`) for side effects
- Subscriptions (`Sub`) for event streams
- Program lifecycle management

```haskell
-- The core pattern
data Program model msg = Program
  { programInit   :: (model, Cmd msg)
  , programUpdate :: msg -> model -> (model, Cmd msg)
  , programView   :: model -> ByteString
  , programSubs   :: model -> Sub msg
  }
```

**`Fizz.Style`** — Declarative styling (lipgloss port)
- Text formatting: `bold`, `italic`, `underline`, `faint`, etc.
- Colors: `foreground`, `background` with all color types
- Layout: `padding`, `margin`, `width`, `height`, alignment
- Borders: multiple styles, per-side control
- Composition: `joinHorizontal`, `joinVertical`, `place`

**`Fizz.Anim`** — Animation primitives (harmonica port)
- Spring physics simulation
- Easing functions (ease-in, ease-out, etc.)
- Frame timing utilities

### Component Layer (Bubbles)

Each bubble follows a consistent pattern:

```haskell
-- State type
data TextInput = TextInput { ... }

-- Constructor
newTextInput :: TextInput

-- Update function (handles relevant messages)
updateTextInput :: Msg -> TextInput -> (TextInput, Cmd Msg)

-- View function
viewTextInput :: TextInput -> ByteString
```

**Available components:**
- `Fizz.Bubbles.Spinner` — Loading indicators
- `Fizz.Bubbles.TextInput` — Single-line text entry
- `Fizz.Bubbles.TextArea` — Multi-line text entry
- `Fizz.Bubbles.Viewport` — Scrollable content
- `Fizz.Bubbles.List` — Selectable lists with filtering
- `Fizz.Bubbles.Table` — Tabular data display
- `Fizz.Bubbles.Progress` — Progress bars
- `Fizz.Bubbles.Timer` — Countdown timers
- `Fizz.Bubbles.Stopwatch` — Count-up timers
- `Fizz.Bubbles.FilePicker` — File system navigation
- `Fizz.Bubbles.Help` — Keybinding help display
- `Fizz.Bubbles.Paginator` — Pagination logic

### High-Level Components

**`Fizz.Form`** — Interactive forms (huh port)
- Field types: text, select, confirm, multiselect
- Validation with error display
- Multi-page form support
- Theming and customization

**`Fizz.Markdown`** — Terminal markdown rendering (glamour port)
- Full CommonMark support
- Code syntax highlighting
- Styled output with configurable themes
- Image placeholders

---

## Development Guidelines

### Adding a New Component

1. **Find the Go source** — Identify the exact file in the Charmbracelet repo
2. **Map the types** — Translate Go structs to Haskell records/ADTs
3. **Write tests first** — Port Go tests, add property tests
4. **Implement with @GoRef** — Every function needs its reference
5. **Benchmark** — Add Criterion benchmarks for view functions
6. **Write an example** — Add an example to the `examples/` directory

### @GoRef Annotation Format

```haskell
-- | Brief description of what this does.
--
-- @GoRef <repo>/<path>:<function_or_type>
--
-- Extended description if needed.
functionName :: ...
```

Examples:
```haskell
-- @GoRef bubbletea/tea.go:Program
-- @GoRef lipgloss/style.go:Render
-- @GoRef bubbles/spinner/spinner.go:Spinner (type)
-- @GoRef bubbles/list/list.go:Model.Update
```

### Example Conventions

If there's a go example, port it to a haskell example in the `examples/` directory.

If not, make your own.

All examples must not use manual escape sequences or attempt to do things like
render their own borders. They should rely on the library to provide the necessary
functionality.

### Test Conventions

```haskell
-- Reference: <go_file>:<test_name>:<line_number>
test_exampleBehavior :: TestTree
test_exampleBehavior = testCase "description matching Go test" $ do
  let result = functionUnderTest input
  result @?= expectedOutput
```

For byte-exact verification:
```haskell
-- Reference: lipgloss/style_test.go:TestRender:57
test_renderBoldRed :: TestTree
test_renderBoldRed = testCase "bold red matches Go output" $ do
  let result = render (bold <> foreground red) "hello"
  -- Exact bytes from Go test
  result @?= "\ESC[1;31mhello\ESC[0m"
```

### Property Testing with Hedgehog

```haskell
-- Complement example-based tests with properties
prop_styleMonoidAssoc :: Property
prop_styleMonoidAssoc = property $ do
  a <- forAll genStyle
  b <- forAll genStyle
  c <- forAll genStyle
  (a <> b) <> c === a <> (b <> c)

prop_renderRoundTrip :: Property
prop_renderRoundTrip = property $ do
  s <- forAll genStyle
  content <- forAll $ Gen.text (Range.linear 0 100) Gen.unicode
  -- Rendering should be deterministic
  render s content === render s content
```

### Performance Requirements

- **Frame budget:** < 16ms for 60 FPS
- **Memory:** No space leaks in the main loop
- **Latency:** Input-to-render < 5ms for simple updates

Benchmark template:
```haskell
benchmarks :: [Benchmark]
benchmarks =
  [ bench "render simple style" $ nf (render simpleStyle) "hello world"
  , bench "render complex style" $ nf (render complexStyle) longContent
  , bench "view spinner" $ nf viewSpinner spinnerModel
  ]
```

---

## Common Patterns

### Handling Messages in Components

```haskell
-- Components define their own message types internally,
-- but expose an update function that works with any parent message type
updateSpinner :: Msg -> Spinner -> (Spinner, Cmd Msg)
updateSpinner msg spinner = case msg of
  TickMsg time _ -> (advanceFrame time spinner, tickCmd spinner)
  _ -> (spinner, none)
```

### Styling Composition

```haskell
-- Build complex styles from simple pieces
baseStyle :: Style
baseStyle = padding 1 2 <> border roundedBorder

errorStyle :: Style
errorStyle = baseStyle <> foreground red <> borderForeground red

successStyle :: Style
successStyle = baseStyle <> foreground green <> borderForeground green
```

### Command Batching

```haskell
-- Combine multiple side effects
onSubmit :: Model -> (Model, Cmd Msg)
onSubmit model =
  ( model { submitted = True }
  , batch
      [ saveToFile (modelData model)
      , printf "Saved successfully\n"
      , tick 0 2000000 (const HideNotification)  -- Hide after 2s
      ]
  )
```

---

## Debugging Tips

### ANSI Output Debugging

```haskell
-- Show escape sequences visibly
import qualified Data.ByteString.Char8 as BS8

debugEscapes :: ByteString -> String
debugEscapes = concatMap showByte . BS.unpack
  where
    showByte 0x1b = "\\ESC"
    showByte c | c < 32 = "\\" ++ show c
    showByte c = [chr (fromIntegral c)]

-- In GHCi
>>> debugEscapes (render bold "hi")
"\\ESC[1mhi\\ESC[0m"
```

### Event Loop Debugging

The Tea runtime uses STM queues. To debug message flow:

```haskell
-- Add tracing to your update function during development
update :: Msg -> Model -> (Model, Cmd Msg)
update msg model = 
  trace ("MSG: " ++ show msg) $
  trace ("MODEL: " ++ show model) $
  actualUpdate msg model
```

---

## Resources

- **Charmbracelet Go source:** https://github.com/charmbracelet
- **Constitution:** `.specify/memory/constitution.md`
- **Feature specs:** `.specify/specs/`
- **Examples:** `examples/`

## Questions?

If unclear about how to port something:
1. Read the Go source thoroughly
2. Check if similar patterns exist in the Fizz codebase
3. Prioritize type safety and performance
4. When in doubt, match Go's observable behavior exactly
