# Advent of Code 2026

This repository contains my solutions to the [Advent of Code 2026](https://adventofcode.com/2026) challenges, implemented in [Lean](https://lean-lang.org/).

## About

Advent of Code is an annual event featuring daily programming puzzles throughout the first 12 days of December. This project uses Lean, a dependently typed functional programming language and proof assistant, to solve these challenges.

## Prerequisites

- [Lean](https://lean-lang.org/install/) compiler installed on your system
- [Lake](https://lean-lang.org/doc/reference/latest/Build-Tools-and-Distribution/Lake/) tool for building the source

## Project Structure

```
.
├── app/           # Lean source files for each day's solution
├── Aoc2026/       # General library for utilities
├── inputs/        # Input files for each day's puzzle
```

## Running Solutions

To run a solution for a specific day:

1. **Prepare the input file**: Place your puzzle input in the `inputs/` directory with the naming convention `dayXX.txt`. For example, for Day 1:
   ```
   inputs/day01.txt
   ```

2. **Compile and run**: Use the following command to compile and execute the solution:
   ```bash
   lake exe dayXX
   ```

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.
