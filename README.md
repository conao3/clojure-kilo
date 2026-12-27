<p align="center"><img src="docs/assets/banner.png" alt="kilo: A small terminal text editor written in Clojure" width="880"></p>
<p align="center"><strong>A small terminal text editor written in Clojure</strong></p>
<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/clojure-kilo" alt="License"></a> <a href="https://github.com/conao3/clojure-kilo/stargazers"><img src="https://img.shields.io/github/stars/conao3/clojure-kilo?style=flat" alt="GitHub stars"></a></p>
<p align="center"><a href="#quick-start">Quick Start</a> | <a href="#keyboard-shortcuts">Keyboard Shortcuts</a> | <a href="#build-and-test">Build and Test</a> | <a href="#license">License</a></p>

Exploring raw terminal I/O, ANSI escape sequences, and viewport scrolling on the JVM rarely fits inside a small codebase. `kilo` implements a minimal read-only terminal file viewer and editor in Clojure, inspired by `antirez/kilo`, using `stty` for raw terminal mode and standard ANSI escape codes.

## Quick Start

Clone the repository and launch `kilo` with or without a target file:

```bash
git clone https://github.com/conao3/clojure-kilo.git
cd clojure-kilo
clojure -M -m kilo.core README.md
```

Running `clojure -M -m kilo.core` with no arguments opens the welcome screen.

![Welcome screen in kilo](images/welcome.png)

![Viewing a file in kilo with status bar](images/editor.png)

## Keyboard Shortcuts

| Key | Action |
| --- | --- |
| Arrow keys | Move cursor up, down, left, or right |
| `Home` / `End` | Jump to start or end of the current line |
| `PageUp` / `PageDown` | Scroll up or down one screen |
| `Ctrl+Home` / `Ctrl+End` | Jump to top or bottom of the file |
| `Ctrl+L` | Toggle line numbers |
| `Ctrl+Q` | Quit |

## Build and Test

- **Raw mode and UI**: Switches the terminal to raw mode via `stty`, renders a bottom status bar, and restores terminal settings on exit.
- **Run tests**: `clojure -M:test`
- **Build standalone uberjar**:

```bash
clojure -T:build uberjar
java -jar target/kilo-standalone.jar README.md
```

## License

Copyright conao3. Licensed under the [Apache License 2.0](LICENSE).
