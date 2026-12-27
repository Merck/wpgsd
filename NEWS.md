# wpgsd (development version)

- The shared-control vignette (#57) adapts the 14-hypothesis graph from
  KEYNOTE-048 with `gMCPLite`, new starting allocations and new transfer
  probabilities. It compares blockwise WPGSD with weighted Bonferroni
  on simulated data, with one PFS analysis and two OS analyses.
  A color-coded comparison shows why only WPGSD rejects H7 and how
  the sequence stops at H8. A planning example uses `gsDesign2` to size
  the trial for OS and compares marginal and joint power with a small
  `simtrial` simulation of all 14 tests.
- `closed_test()` retains crossings of each local test across analyses.
  It rejects incomplete observations and excludes zero-spend tests.
- `adjusted_seq_p()` returns local and adjusted sequential p-values and
  limiting intersections. Fixed spending is inverted at constant spending
  fractions. The search expands beyond its initial interval when needed.
- All four boundary methods support a single analysis. Cumulative spending
  must be nondecreasing and cannot exceed overall alpha.
- Labeled matrices and S7 objects can be used for testing in either order.
  Unlabeled multi-look, multi-hypothesis matrices require `corr_order`.
  Reordering event rows no longer changes overlap correlations.
- `generate_event_table_cc()`, `generate_event_table_ol()` and
  `generate_event_table_()` now return `H1`, `H2`, `Analysis`, `Event` in
  place of `one_hypothesis`, `another_hypothesis`, `analysis`, `common_events`.
  Mixed-arm counts are descriptive only.
- The Dunnett vignette uses upper-tail p-values for interim futility
  and shows how the joint cutoff can change the closed decision.
- Use `type = "common_control"` in `generate_corr()`, `compute_correlations()`
  and `generate_corr_s7()` for Dunnett comparisons. These now use arm
  information or a fixed `allocation` to weight the shared control across
  analyses. The default for overlapping populations is unchanged (#55).
- `generate_event_table()` now returns integer hypothesis indices so its
  output can go directly into the correlation functions and `EventTable()`.

# wpgsd 0.3.0

## New Features

- **Dunnett-type dose-finding vignette**: Added new vignette demonstrating Dunnett-type group sequential design with 2 experimental arms vs. common control and 3 analyses (2 interims + final), exercising correlation computation for K > 2.

## Improvements

- Completed S7 wrapper function elimination and validation refactoring.
- Organized help files into logical sections for better usability.
- Removed empty `adj-seq-p-simplified.Rmd` vignette that caused UNKNOWN TITLE in pkgdown navigation.

## Bug Fixes

- Fixed `generate_corr()` correlation computation for K > 2 analyses: within-hypothesis and between-hypotheses loops now correctly enumerate all analysis pairs.
- Fixed S7 `EventTable` validator to allow single-analysis and single-hypothesis event tables (e.g., after subsetting).
- Fixed `validate_event_data_core()` crash when non-numeric data is passed to `floor()` checks.
- Fixed inconsistent error message formatting in diagonal entry validation (`paste` → `paste0`).
- Corrected test expectations to match actual validation error messages.

# wpgsd 0.2.0

## Major Features

- **S7 Class System Integration**: Complete implementation of S7 classes for enhanced type safety and validation
  - `EventTable` class with robust validation for event data structures
  - `CorrelationMatrix` class with symmetry and positive definiteness validation
  - Improved `generate_corr()` function with S7 class support

## Code Quality Improvements

### Validation System Refactoring
- **Eliminated ~80% code duplication** between `check_event_data()`, `validate_event_table_data()`, and `EventTable` validator method through centralized `validate_event_data_core()` function
- **Improved validation consistency** with three validation levels: "basic", "strict", and "s7" to support different use cases
- **Enhanced error handling** with clearer, more specific error messages for validation failures
- **Relaxed Event value requirements** to allow non-integer values (e.g., 100.5 events) while maintaining H1, H2, and Analysis as positive integers

### S7 Class Implementation Improvements  
- **Removed redundant wrapper functions** `new_event_table()` and `new_correlation_matrix()` following S7 best practices
- **Enhanced S7 class documentation** with comprehensive parameter descriptions, validation details, and usage examples
- **Improved API consistency** by using direct S7 class constructors (`EventTable()`, `CorrelationMatrix()`) throughout codebase
- **Updated all examples and tests** to use proper S7 constructor patterns instead of wrapper functions

### Testing and Documentation Updates
- **Updated test suite** to reflect validation changes and S7 constructor usage
- **Regenerated package documentation** with roxygen2 to remove deprecated wrapper function documentation
- **Enhanced code maintainability** through consolidated validation logic and cleaner S7 implementation

## Bug Fixes and Improvements

- Fixed correlation matrix validation tolerance issues (improved numerical precision handling with 1e-12 tolerance)
- Resolved non-ASCII character issues in documentation for better portability
- Added missing `@export` tags for proper function exports
- Enhanced roxygen2 documentation with clearer parameter descriptions

## Documentation and Vignettes

- **Significantly improved `adj-seq-p` vignette**:
  - Reduced code repetition by ~80% through systematic helper functions
  - Enhanced readability while maintaining technical accuracy
  - Added comprehensive multiplicity strategy visualization
  - Improved mathematical notation and explanations
  - Added proper citations (@zhao2025adjusted)
- Updated correlation calculation vignette with S7 class examples

## Package Infrastructure

- Enhanced unit tests with 132+ passing test cases
- Improved package build process with better error handling
- Updated NAMESPACE with proper exports
- Enhanced pkgdown documentation site generation

# wpgsd 0.1.0

- Initial release.

The wpgsd package is now available on GitHub, install it with

```
remotes::install_github("Merck/wpgsd")
```

If you prefer to use a specific version, install it with

```
remotes::install_github("Merck/wpgsd@v0.1.0")
```

where `v0.1.0` is the GitHub release version number.
