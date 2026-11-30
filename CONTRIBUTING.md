# Contributing to territorios_negros

Thank you for considering contributing to this research project!

## How to contribute

1.  **Report bugs**: Use the GitHub issues tracker.
2.  **Suggest enhancements**: Open an issue to discuss.
3.  **Code contributions**:
    - Fork the repository.
    - Create a new branch for your feature or fix.
    - Ensure you use `renv` to maintain dependencies.
    - Run the tests (`make test`) and check the summary.
    - If output columns change, update `data/metadata/data_dictionary.md`.
    - Submit a pull request.

## Project Standards

- Follow the directory structure:
    - `src/` for pipeline scripts.
    - `src/utils/` for reusable functions.
    - `data/` for datasets (organized in 1_bronze, 2_silver, 3_gold).
    - `sandbox/` for drafts and local tests.
    - Use `renv` for dependency management.

## Code of Conduct

Please be respectful and professional in all interactions.
