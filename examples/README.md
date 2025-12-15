# Hex Examples

This directory contains example applications demonstrating the Hex terminal UI library.
Many of these are direct ports from the [Bubbletea examples](https://github.com/charmbracelet/bubbletea/tree/master/examples).

## Running Examples

All examples can be run with Stack:

```bash
stack run example-<name>
```

For example:
```bash
stack run example-tea
stack run example-tabs
```

## Core Pattern Examples

Direct ports from Bubbletea demonstrating fundamental patterns:

| Example | Go Reference | Description | Run Command |
|---------|--------------|-------------|-------------|
| tea | simple | Basic Elm Architecture counter | `stack run example-tea` |
| tabs | tabs | Tabbed interface navigation | `stack run example-tabs` |
| split-editors | split-editors | Resizable split panes | `stack run example-split-editors` |
| timer | timer | Countdown with tick subscriptions | `stack run example-timer` |
| help | help | Help bubble overlay | `stack run example-help` |
| altscreen | altscreen-toggle | Alternate screen modes | `stack run example-altscreen` |
| mouse | mouse | Mouse click/scroll handling | `stack run example-mouse` |

## Async/Command Examples

Demonstrating asynchronous operations and commands:

| Example | Go Reference | Description | Run Command |
|---------|--------------|-------------|-------------|
| http | http | Fetch URL with loading state | `stack run example-http` |
| exec | exec | Run external commands | `stack run example-exec` |
| package-manager | package-manager | Concurrent downloads | `stack run example-package-manager` |
| realtime | realtime | Streaming updates | `stack run example-realtime` |
| result | result | Return value from TUI | `stack run example-result` |

## Advanced Pattern Examples

Complex patterns and architecture:

| Example | Go Reference | Description | Run Command |
|---------|--------------|-------------|-------------|
| chat | chat | Chat bubble interface | `stack run example-chat` |
| sequence | sequence | Sequential command execution | `stack run example-sequence` |
| composable-views | composable-views | Nested component composition | `stack run example-composable-views` |
| pipe | pipe | Read from stdin | `stack run example-pipe` |
| suspend | suspend | Suspend/resume TUI | `stack run example-suspend` |

## Component Demos

Demonstrations of individual Hex.Bubbles components:

| Example | Description | Run Command |
|---------|-------------|-------------|
| spinner | Animated spinner styles | `stack run example-spinner` |
| textinput | Text input with validation | `stack run example-textinput` |
| list | Navigable selection list | `stack run example-list` |
| table | Data table with headers | `stack run example-table` |
| progress | Animated progress bars | `stack run example-progress` |
| viewport | Scrollable content area | `stack run example-viewport` |

## Styling & Layout Demos

Demonstrating Lipgloss-equivalent functionality:

| Example | Description | Run Command |
|---------|-------------|-------------|
| styling | Colors, borders, padding | `stack run example-styling` |
| layout | Layout composition | `stack run example-layout` |
| markdown | Markdown rendering | `stack run example-markdown` |

## Framework Demos

Hex-specific features:

| Example | Description | Run Command |
|---------|-------------|-------------|
| regions | Concurrent output regions | `stack run example-regions` |
| animation | Spring physics & easing | `stack run example-animation` |
| form | Interactive forms | `stack run example-form` |

## Complete Applications

More complete applications showing real-world usage:

| Application | Description | Run Command |
|-------------|-------------|-------------|
| todo | Todo list manager with persistence | `stack run example-todo` |
| filebrowser | File browser with preview | `stack run example-filebrowser` |
| stopwatch | Multi-timer stopwatch | `stack run example-stopwatch` |

## Key Controls

Most examples use these common controls:

- **q** or **Esc** - Quit
- **↑/↓** or **j/k** - Navigate up/down
- **Enter** - Select/Confirm
- **Tab** - Switch focus/pane
- **Space** - Toggle/Interact

## Non-Interactive Mode

All examples support running without a TTY (e.g., in CI or piped output).
In this mode, they display a static preview of their UI and exit.

## Library Coverage

The examples demonstrate the following Hex modules:

- `Hex.Tea` - Elm Architecture runtime
- `Hex.Input` - Key and mouse input parsing
- `Hex.Sequence` - ANSI escape sequences
- `Hex.Style` - Terminal styling (colors, borders)
- `Hex.Layout` - Layout composition
- `Hex.Anim` - Spring animations and easing
- `Hex.Bubbles.*` - Reusable TUI components
- `Hex.Form` - Interactive forms
- `Hex.Markdown` - Markdown rendering
- `Hex.Regions` - Concurrent output regions
