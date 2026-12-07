# Pattern Explorer 3

Ask for a prediction, enter what actually happened, then watch the search adapt. This standalone Fortran program uses arithmetic and string operations. It runs offline and has no sequence lookup table or pretrained model.

## See the program correct itself

Extract the ZIP and open a terminal in the Explorer-3 folder. On an x86-64 Linux computer run

```sh
chmod +x pattern-linux-x86_64
./pattern-linux-x86_64 --live --top 1 1 2 4
```

It locks in 8 for term 4. Type **7** and press Enter. It logs a miss and searches again. Now type **11**, then **16**, each on its own line. The new rule adds n − 1 to the preceding value. Both checks should match. Press Enter on a blank line to finish.

With no arguments, the program asks for the number of terms and then for one term per line. It automatically enters live mode after the first analysis of a complete list. Add --batch to stop after the initial analysis. When you supply terms on the command line, omit the count and add --live if you want to keep going.

## Test a sequence you already know

```sh
./pattern-linux-x86_64 --holdout 4 --top 1 1 2 4 7 11 16 22
```

The program first receives only the first three values. It locks the next prediction before checking the actual term. After a miss it adds that observation, drops the failed rule, searches again and scores only later terms against the replacement. For a correct numeric prediction the held-out test keeps the current rule. Live mode updates the search after each new observation. Text mode runs the string search after each observation.

| Term | Predicted | Actual | Verdict |
|---|---:|---:|---|
| 4 | 8 | 7 | Miss, search again |
| 5 | 11 | 11 | Match |
| 6 | 16 | 16 | Match |
| 7 | 22 | 22 | Match |

The score stays at **3 out of 4**. The final fit sees all seven terms and suggests 29, 37 and 46. Future values remain unverified until you supply them. A missing forecast is recorded separately and contributes no match. Live scores start fresh after the initial held-out check.

## Try a nested rule

```sh
./pattern-linux-x86_64 --holdout 3 --explain 225 1225 10609 96721 815409 6265009 44395569 294431281 1850290225 11125819441 64495173681 362547290161 1985368358961
```

From the first ten terms the search reconstructs **a(n) = ((n^2 + 3) × 2^n + 7)^2**. It then checks positions 11, 12 and 13. The example uses no supplied formula. A caret denotes exponentiation. A single star denotes multiplication. The first index is 1.

## More experiments

```sh
# Increase the initial number of layers and the number of expressions retained.
./pattern-linux-x86_64 --depth 10 --beam 36 --explain --holdout 4 1 2 4 7 11 16 22

# Split two interleaved sequences.
./pattern-linux-x86_64 1 100 4 90 9 80 16 70 25 60

# Infer a missing value and verify against known terms on both sides.
./pattern-linux-x86_64 1 1 2 3 5 '?' 13 21 34 55

# Test mixed letter and number fields, then supply more strings.
./pattern-linux-x86_64 --text --holdout 2 --live A1 B4 C9 D16 E25 F36

# Learn parallel symbol substitutions.
./pattern-linux-x86_64 --text 0 01 0110 01101001
```

## Options

Put options before any data. Run with --help for a short reference.

| Option | Effect |
|---|---|
| --live | Ask for each actual next value until a blank line, EOF or 256 total terms |
| --batch | End after the initial analysis, including in prompted mode |
| --holdout H | Reserve the last 0–32 terms for sequential checks. Leave at least 3 training terms |
| --depth D | Set the initial maximum extra expression layers to 1–24, default 6 |
| --beam B | Retain up to 4–96 promising expressions per extra layer, default 20 |
| --explain | Show forward differences and extra search counts when applicable |
| --fast | Skip expensive numerical passes. Incompatible with explicit depth or beam settings |
| --top K | Print up to 1–5 distinct numerical outcomes, default 3. The first is scored |
| --next N | Print up to 1–32 future numeric values, default 3. Only the next one is locked in live mode |
| --numbers | Require valid numeric input, allowing ? for unknown terms |
| --text | Treat every term literally, including leading zeros and question marks |
| -- | Treat all remaining arguments as data |

The default numeric holdout is zero below seven complete terms. Otherwise the program holds back one quarter of the list rounded down, up to three terms. Use --holdout 0 to disable this check. Text holdout is opt-in. Text predictions are one string at a time. Gap recovery uses separate equation fitting. Live mode and positive holdouts require a complete series.

## How the mathematics works

1. **Generate and compare expressions.** Combine the index, small constants and earlier values with +, −, ×, ÷ and integer powers. Fit multipliers and offsets. The basic search removes duplicates by comparing exact values. It also examines forward differences, rational expressions, polynomial coefficients, linear recurrences and up to eight interleaved branches.
2. **Expand the search.** With at least six complete terms the additional search grows expression trees in layers. It prioritizes candidates using squared correlation on up to ten sample values. This ranking uses floating point. Every proposed numeric rule must then reproduce all the observations using exact arithmetic from its stated seeds. The generated formula is parsed and evaluated independently. A high correlation alone never passes.
3. **Fit combinations.** Solve for weights of two generated expressions or polynomial multipliers and offsets of generated powers and quotients. When terms are exact powers, the search can use integer bisection to undo a power, fit the simpler series and raise the new expression back to the original power. The reconstructed rule must pass a fresh check on the original terms.
4. **Learn how far back to look.** Ordinary linear systems try up to twelve previous terms. For longer lists the Berlekamp–Massey algorithm over rational numbers can increase the recurrence order as discrepancies appear. It requires at least two more observations than twice the order. The arithmetic and formula length limits still apply.
5. **Retest.** After each numeric miss the extra search allowance grows by two layers and four retained candidates for up to four misses, within the caps. A sufficiently simple exact fit can skip expensive passes. Explicit depth and beam options request the extra search even for simple fits. They set ceilings, and a good fit can end the search early. Unknown future terms are never used as evidence. At the end of a held-out run the program refits the full list.
6. **Handle uncertainty.** A complexity score prefers short descriptions and fewer initial values. It is a heuristic. Alternatives with the same forecast vector are grouped. If a compact forecast cannot be verified, interpolation can reproduce the observations. The program withholds its extrapolation. A new observation can trigger a fresh search.

The displayed numerical rules contain only arithmetic and prior terms. The source uses Fortran subroutines and language intrinsics for parsing, bookkeeping, comparisons and arithmetic. There are no user-defined FUNCTION procedures. The text search uses concatenation, aligned runs, substitutions, byte positions, prefixes, repeating blocks and numeric fields. Printable ASCII gives the most reliable results.

## Limits

No finite sample guarantees a unique rule. Both n^2 and n^2 + (n−1)(n−2)(n−3)(n−4) match 1, 4, 9, 16. At position five they predict 25 and 49. The search is finite and prunes expressions, so a real rule can be missed. A miss stays in the score. A corrupted observation can eliminate an otherwise useful rule because the program requires an exact fit.

Supply 1–256 nonblank terms of up to 128 bytes each. Leading and trailing spaces are trimmed. Text output is limited to 256 bytes. For numbers use signed integers, decimals or fractions with positive denominators. Scientific notation is unsupported. Automatic mode switches to strings when a term other than ? fails numeric parsing. Quote '?' when passing it in a shell. A gap requires at least three known values and enough independent equations to solve the selected model.

The exact engine uses 128-bit integer intermediates and bounds input components before reduction and calculated components after reduction at 10^18 in magnitude. Integer exponents range from −128 through 128. Unsafe or undefined operations stop a forecast. The extra search limits intermediate expressions to 460 characters. The main rule buffer is 1024 characters. Substitution search is limited to 16 recurring printable symbols and 25,000 search nodes. All learning occurs within a run.

## Build and verify

The bundled executable is for Linux x86-64. The single source file builds with GNU Fortran and 128-bit integer support.

```sh
gfortran -std=f2008 -O3 -frecursive pattern3.f90 -o pattern
./pattern --help
sh test.sh ./pattern
sh examples.sh ./pattern
```

For the bundled build, run **sh test.sh** and **sh examples.sh** from this folder. The first suite contains 93 checks, including earlier regression tests. The second replays fifteen arithmetic development examples with three values held back per list. These examples are reproducible demonstrations, not a general accuracy estimate. The executable reads neither test script.
