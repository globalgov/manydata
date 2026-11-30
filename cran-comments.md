## Test environments

* local R installation, macOS 27.0.1, R 4.6.1
* macOS Tahoe 26.6.2 (on Github), R 4.6.1
* Windows Server 2025 x64, build 26100 (on Github), R 4.6.1
* Ubuntu 24.04.5 LTS (on Github), R 4.6.1

## R CMD check results

0 errors | 0 warnings | 0 notes

- This version removes functions that were deprecated or defunct before 2026
- `{caret}` and `{glmnet}` moved from Imports to Suggests

## Reverse dependencies

- manystates 1.0.3: R CMD check passes with this version, including examples, tests, and vignettes
