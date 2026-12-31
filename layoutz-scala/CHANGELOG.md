# Changelog

All notable changes to layoutz will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [1.0.0] - 2026-12-30

With layoutz 1.0 the runtime has been rewritten.

Apps now get mouse clicks and scrolling, keyboard focus, select lists, scrollable viewports,
overlays for popups, and layouts that adapt to the terminal size and redraw when you resize it.

Views can be tested without a terminal... render them at a given size, or simulate clicks and
keypresses.

From here on breaking changes will be rare(ish). This release does have some notable ones:

    0.8                                     1.0
    Scala 2.12                              2.13 or 3
    def view(s: State): Element             View[Msg] if it sends messages, Element still works
    layout(..)                              vstack(..), layout is deprecated
    run(quitKey = k)                        run(quitKeys = Seq(k))
    run(renderIntervalMs = 50)              run(maxFps = 20)
    run(clearOnStart = false)               run(inline = true)
    run(tickIntervalMs = ..)                gone, no longer needed
	
The TL;DR is the there isn't just an `Element` abstraction anymore. The core building block is `View[M]` where
`M` is the message fired off on clicks or mouse actions.

### Added
- `onClick/Scroll` etc etc all mouse and focus functions
- `fill/Width` and all the resizing functions
- viewports, selectLists, overlays
- `Sub.time.everyFrame` for animation

### Changed
- `run` returns the state the app ended with, and `update` can return just the state
- Full-screen apps use the alternate screen, and only the cells that changed are written

### Fixed
- Symbol emoji like ✅ are measured as two cells, so they no longer push borders out
- Zero-width joiners and variation selectors no longer take a cell of their own after a wide emoji

## [0.8.0] - 2026-07-12

### Added
- Inline raster images via the kitty graphics protocol
- One-shot `Ask.*` prompts that collapse to a single line once answered
- `loader` for wrapping `Iterable`s and `Iterator`s with a live progress bar or spinner, with chainable styles
- Clipboard commands: `Cmd.clipboard.read`, `Cmd.clipboard.write`.
- Terminal commands: `Cmd.setTitle`, `Cmd.showCursor`, `Cmd.hideCursor`.
