# advent-of-code-clj

Collection of solutions for advent of code

## Installation

## Usage

## Options

## Building the notebooks

Run from the repository root to build all Clay notebooks into `_site/new`:

```sh
make build-clay
```

### 2025 project

`projects/aoc2025` has its own dependencies, source files and tests. The notebook
namespaces remain `y2025.d01` through `y2025.d11`. Shared helpers and input loading
live in `libraries/aoc-common` and `libraries/aoc-input`.

Run these commands from the repository root:

```sh
make test-2025
make build-2025
clojure -M:poly info
clojure -M:poly check
clojure -M:poly test project:aoc2025 :all
```

The 2025 build uses an isolated classpath and writes to `_site/new/2025/index.html`.
It also runs as part of `make build-clay`, including through the existing Pages
workflow. Builds need the existing `INPUT_SALT` setup and encrypted files under
`input/2025`; the example tests do not.

This is the first step towards Polylith. The year-specific code is project-local
source, and the shared code is packaged as local libraries, not bricks.

## Outdated dependencies:
To see outdated dependencies:
```
clojure -M:outdated
```
To upgrade:
```
clojure -M:update
```
