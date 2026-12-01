# advent-of-code-clj

Collection of solutions for advent of code

## Installation

## Usage

## Options

## Building the notebooks

Run from the repository root to build all Clay notebooks into `_site/new`:

```sh
make build-clay
make build-2025
```

### 2025 project

`projects/aoc2025` has its own dependencies, source files and tests. The notebook
namespaces remain `y2025.d01` through `y2025.d11`. Shared helpers and input loading
live in `libraries/aoc-common` and `libraries/aoc-input`.

Run these commands from the repository root:

```sh
clojure -M:aoc2025:test-2025 -d projects/aoc2025/test
make build-2025
clojure -M:poly info
clojure -M:poly check
clojure -M:poly test project:aoc2025 :all
```

The 2025 build uses an isolated classpath and writes to `_site/new/2025/index.html`.
The Pages workflow builds the legacy notebooks first, then calls `make podman-2025`
before uploading `_site`. Local builds need both commands shown above.
`make build-clay` only builds the legacy Clay notebooks. Builds need the existing
`INPUT_SALT` setup and encrypted files under `input/2025`; the example tests do not.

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
