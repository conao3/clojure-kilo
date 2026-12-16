<p align="center"><img src="docs/assets/banner.png" alt="clojure-kilo: A small terminal text editor written in Clojure" width="880"></p>

<p align="center"><strong>A small terminal text editor written in Clojure</strong></p>

<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/clojure-kilo" alt="License"></a> <a href="https://github.com/conao3/clojure-kilo/stargazers"><img src="https://img.shields.io/github/stars/conao3/clojure-kilo?style=flat" alt="GitHub stars"></a></p>

<p align="center"><a href="#installation">Install</a> | <a href="#usage">Usage</a> | <a href="#keyboard-shortcuts">Keyboard Shortcuts</a> | <a href="#license">License</a></p>

<h1>clojure-kilo</h1>

A minimal terminal text editor written in Clojure, inspired by [kilo](https://github.com/antirez/kilo).

## Overview

clojure-kilo is a lightweight, terminal-based text editor that demonstrates the foundations of a terminal editor in Clojure: raw terminal mode, cursor navigation, scrolling, and a status bar. It currently opens files for viewing only and does not modify them.

## Features

- File viewing with tab expansion
- Cursor navigation with arrow keys, page keys, and whole-file jumps
- Optional line numbers that stay visible while scrolling horizontally
- Horizontal and vertical scrolling
- Status bar with file information and cursor position
- Cross-line cursor movement

## Requirements

- Java 11 or later
- A terminal with ANSI escape sequences and a POSIX `stty` command
- [Clojure CLI](https://clojure.org/guides/install_clojure) 1.11+

## Installation

```bash
git clone https://github.com/conao3/clojure-kilo.git
cd clojure-kilo
```

## Usage

### Running with Clojure CLI

```bash
clojure -M -m kilo.core [filename]
```

With a file name, the editor shows the file and the status bar (screenshots use sample data):

<img src="images/editor.png" width="836" alt="clojure-kilo editing a sample C file">

Without a file name, it shows the welcome screen:

<img src="images/welcome.png" width="836" alt="clojure-kilo welcome screen">

### Building and Running as Uberjar

```bash
clojure -T:build uberjar
java -jar target/kilo-standalone.jar [filename]
```

### Running the Tests

```bash
clojure -M:test
```

## Keyboard Shortcuts

| Key | Action |
|-----|--------|
| Arrow keys | Move cursor |
| Home | Go to beginning of line |
| End | Go to end of line |
| Page Up | Scroll up one screen |
| Page Down | Scroll down one screen |
| Ctrl+Home | Go to the beginning of the file |
| Ctrl+End | Go to the end of the last line |
| Ctrl+L | Toggle line numbers (off by default) |
| Ctrl+Q | Quit |

Line numbers are hidden if the terminal is too narrow to show both the numbers and file text. Ctrl+Home and Ctrl+End depend on the terminal forwarding those key combinations to the editor.

## License

This project is available as open source.
