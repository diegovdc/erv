# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- Pitch-wheel visualizer with ratio/cents labels, resize support, and played-note highlighting.
- Shared played-note highlighting helpers for the lattice and pitch-wheel visualizers.
- Horogram visualizer with cell and ring styling, highlighting, save/close APIs, and documentation.
- `cps->name2` for limit-based prime-factor note naming, including the 53-limit and a `cps->name*` fallback for higher prime limits.
- Public `erv.mos.core` facade exposing `make-mos`, `make-all`, and `gen->scale-data-vec`.
- Completed cross-platform `erv.types` schemas and validation coverage for all scale-data producers, including NEJI, archive, MOS, EDO, CPS, SCL, and Meru data.
- Human-readable data-type reference in `doc/types.org`.
- Public `close-lattice!` and `close-pitch-wheel!` APIs for closing visualizer sketches and cleaning up registry entries.
- MOS public API reference in `doc/mos.org` and README.
- CPS public API reference in `doc/cps.org`.
- Meru public API reference in `doc/meru.org` and README.
- Test coverage for CPS utility helpers and shared scale note helpers.

### Changed

- Moved the horogram visualizer from `erv.horogram.v1.core` to `erv.visualizers.horogram.v1.horogram`.
- Consolidated MOS namespaces:
  - `erv.mos.mos` → `erv.mos.degrees`
  - `erv.mos.v3.core` → `erv.mos.ratios`
  - Changed `erv.mos.submos/make-all-submos` to `make-all`, with generator-first arguments.
  - Changed `erv.mos.ratios/gen->mos-ratios` to `gen->scale-data-vec`; it now returns a vector.
  - Renamed `mos?` to `degree-mos?` in `erv.mos.degrees` and `ratio-mos?` in `erv.mos.ratios`.
- Removed the unused `erv.mos.core` presets.
- Updated Clojure, ClojureScript, and shadow-cljs dependency versions.
- Updated internal consumers and documentation for the new MOS and visualizer namespaces.
- Optimized `erv.mos.zig-zag/zig-zag` to generate mediants lazily and stop at `:max-denom`; `mos-sizes` and `gen->scale-data-vec` now forward `max-len` as `max-denom`.
- Marked CPS implementation helpers private and replaced the CPS denominator helper with `erv.utils.core/decompose-ratio`.
- Removed the duplicated ClojureScript format helper from `erv.cps.core`; use `erv.utils.impl/format`.
- Moved `+cents`, `+degree`, and `+degrees` from `erv.cps.utils` to `erv.utils.scale`.
- Fixed renamed CPS utility references and cleaned up `erv.cps.utils`.
- Renamed `erv.cps.utils/make-degree->note` to `degree->note`.
- Renamed `erv.mos.core/make-mos` to `make`.
- Pitch-wheel now defaults to a 24 FPS draw rate and accepts a `:frame-rate` option.

### Deprecated

- `erv.mos.submos/make-all-submos`, now an alias for `make-all`.
- `erv.mos.ratios/gen->mos-ratios`, now an alias for `gen->scale-data-vec`.
- `mos?` in `erv.mos.degrees`, now an alias for `degree-mos?`.
- `mos?` in `erv.mos.ratios`, now an alias for `ratio-mos?`.

### Removed

- Moved `archive.scala`, its tests, and the Scala archive data to the `scale-archives` repository.
- The old `erv.mos.mos` and `erv.mos.v3.core` namespaces, replaced by `erv.mos.degrees` and `erv.mos.ratios`.
- The old `erv.mos.core` Kalyan/Marwa presets.

### Fixed

- Fixed ClojureScript NEJI scale generation by making `ratios-sequence` and the ratio-proximity helpers handle native numeric values alongside exact ratios.
- Pitch-wheel labels now show a note at the period as `1` instead of the period value.
- Pitch-wheel labels and played-note highlights now support native EDO ratios in ClojureScript.
- Pitch-wheel scale concatenation now sorts and deduplicates mixed exact/native ratios safely.
- `erv.utils.core/period-reduce` now supports native numeric ratios, fixing `rotate-scale` and pitch-wheel labels.
- Fixed `erv.lattice.v2/gen-coords` to preserve native subgroup keys in ClojureScript.
- Fixed `erv.utils.scale/scale-intervals` to handle exact ratios with native periods and native-ratio scales.
- SCL export now preserves fractions up to the numerator/denominator limit in both Clojure and ClojureScript, and converts larger ratios to cents.
- SCL cents output now always includes a decimal point in ClojureScript, and the implicit 1/1 is correctly replaced by the period for mixed exact/native scales.
- Added an optional `:label` string to scale notes for custom visualizer labels.
- Added optional lattice virtual nodes with `:virtual-nodes` (default true), and per-note lattice node styling via `:lattice/config`.
- Added optional pitch-wheel virtual guide lines via `:virtual-lines`, drawn as dashed lines without affecting intervals, arcs, or highlighting.
- Made `archive.scala` JVM-only (`.clj`), with parsed archive entries now including a SHA-256 `:id` and raw `:content`.
- Moved SCL parsing helpers into `erv.scale.scl`, including `parse-scl`, with `archive.scala` delegating to them.
- Thinned lattice virtual node outlines, reduced virtual label size, and added `:virtual-node-labels` to hide virtual labels.
- Lattice layout now includes label extents when fitting and centering, uses fixed screen-pixel padding (default 8, configurable with `:view-padding` and `set-view-padding!`), and prevents right-edge label clipping.
- Lattice layout now includes node marker radii, preventing edge-clipped node circles.
- Added `:background-color` and `:line-color` options to the lattice and pitch wheel, and `:line-color` to the horogram.
- Added a `:line-width` option to the horogram for thicker cell, radial, and ring borders.
- Horogram ring boundaries are now drawn as true ellipses instead of per-cell polygon strokes, avoiding wavy borders at thick line widths.
- Fixed lattice played-note highlights being covered by node markers.
- Period-reduced generators above the period in `pattern-1-over-x`, so `zig-zag`, `mos-sizes`, and explicit `:sizes` in `gen->scale-data-vec` agree with the bounded generator.
- SCL parsing now combines header descriptions with trailing footer comments, bounds pitch rows by the declared note count, and throws on malformed pitch tokens.
- SCL scale periods given as cents values are now converted to ratios, matching pitch row parsing.

[Unreleased]: https://github.com/diegovdc/erv/compare/0.0.16...HEAD
