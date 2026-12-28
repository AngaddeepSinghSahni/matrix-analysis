# Matrix Explorer

A tool that takes a matrix and tells you everything about it, with all the core maths written in **Haskell** using exact fractions, so there are no rounding errors. It works with complex numbers too.

> **Status: work in progress.** The core linear algebra (Tiers 1 and 2) is done, tested and working in the terminal. The website and more advanced features are planned and listed below.

I'm a first-year Maths & Computer Science student at the University of Bristol, building this to learn Haskell properly and to apply what I'm learning in linear algebra.

## Why exact arithmetic?

With decimals, `0.1 + 0.2` isn't exactly `0.3`, and rank or independence checks can quietly give wrong answers. Using `Rational` means `1/3` stays `1/3`, so every result is exactly correct.

## What it can do right now

**Tier 1: the core**
- **Enter a matrix in the terminal** (whole numbers, fractions like `1/2` and complex numbers like `1/2-3i`), with clear errors and another go if the input is bad
- **Full report** on the matrix, covering everything below
- Elementary row operations: swap, scale, add a multiple of a row
- **Row echelon form (REF)** and **reduced row echelon form (RREF)**
- **Step-by-step working** for the REF, RREF and inverse, showing each row operation and the matrix after it
- Pivot positions, **rank** and **nullity** (rank-nullity theorem)
- Whether the **columns** or **rows** are linearly independent, and which columns are free (have no pivot)
- **Determinant**, computed from the row operations (each swap and scale is tracked)
- **Inverse**, via augmented row-reducing `[A | I]`, with a clear reason when there isn't one
- Input validation (rejects ragged or empty matrices)

**Tier 2: a more complete picture**
- Bases for the **column space**, **row space**, **null space** and **left null space**
- **Solving `Ax = b`**, with the general solution when there are infinitely many
- **LU decomposition** (`PA = LU`)
- Special properties: symmetric, orthogonal, nilpotent and more
- Trace, and splitting a square matrix into symmetric and skew-symmetric parts

## Running it

You need [GHC](https://www.haskell.org/ghcup/) installed.

To enter your own matrix and get a full report on it:

```
runghc Main.hs
```

Type each row on its own line with spaces between the numbers, e.g. `1 1/2 -3`.

To try the other functions, load them in ghci:

```
ghci MatrixOps.hs
```

Then, for example:

```haskell
rref [[1,2],[3,4]]
determinant [[1,2],[3,4]]
inverse [[1,2],[3,4]]
rank [[1,2,3],[2,4,6]]
```

## Running the tests

```
runghc Tests.hs
runghc Properties.hs
```

`Tests.hs` checks known answers and bad input. `Properties.hs` checks that theorems hold on random matrices, and needs QuickCheck (`cabal install --lib QuickCheck`).

## Roadmap

### Tier 1: the core (done)
- **✓** Row operations, REF and RREF, with every step recorded
- **✓** Rank, nullity, pivots and independence
- **✓** Determinant and inverse
- **✓** Skip logging no-op steps (e.g. scaling a row by 1)
- **✓** `freeColumns`, to explain why columns are dependent
- **✓** Return a clear error (`Either String`) instead of `Nothing` when there is no inverse or determinant
- **✓** Terminal input: ask for the size and each row, and re-ask on bad input
- **✓** A single `Report` type bundling every result, ready to turn into JSON
- **✓** Print the full report in the terminal
- **✓** Show the steps for the REF, the RREF and the inverse, with the matrix after each one
- **✓** Neat plain-text printing of matrices and fractions

### Tier 2: a more complete picture of a matrix (done)
- **✓** Bases for the column space, row space and null space
- **✓** Left null space
- **✓** Solving `Ax = b`: unique, none, or infinitely many solutions, with the general solution
- **✓** Matrix multiplication, powers, trace
- **✓** LU decomposition, with a permutation matrix for the row swaps
- **✓** Checks: symmetric, skew-symmetric, diagonal, triangular, orthogonal, normal, idempotent, nilpotent
- **✓** Splitting a square matrix into symmetric and skew-symmetric parts

### Testing (done so far)
- **✓** Hand-written tests for known answers and bad input
- **✓** QuickCheck tests, each run on 100 random matrices:
  - `rref` applied twice gives the same result as applying it once
  - rank of `A` equals rank of `Aᵀ`
  - `det(Aᵀ) = det(A)`
  - `A × A⁻¹ = I` whenever the inverse exists
  - there is an inverse exactly when the determinant isn't 0
  - `A` times every null space vector is zero, and the same for the left null space
  - the vectors in each basis are independent
  - solutions to `Ax = b` really work, and there are none exactly when adding `b` raises the rank
  - `PA = LU`, with `L` and `U` triangular
  - the symmetric and skew-symmetric parts add up to the original matrix
  - showing a complex number and reading it back gives the same number

### Tier 3: advanced (next up)
Complex numbers (done):
- **✓** Exact complex entries like `1/2-3i`, where both parts are fractions
- **✓** The adjoint (conjugate transpose), and checks for Hermitian and unitary matrices

Eigenvalues:
- [ ] Characteristic polynomial (exact), with a Cayley-Hamilton check
- [ ] Rational eigenvalues and eigenspaces, and whether the matrix is diagonalizable
- [ ] Positive definiteness via leading principal minors

Vectors and geometry:
- [ ] Gram-Schmidt (orthogonal basis, kept exact)
- [ ] Projection onto the column space
- [ ] Least squares: the closest answer when `Ax = b` has no solution
- [ ] What a 2×2 matrix does to the plane (rotation, reflection, shear and so on)

More tools:
- [ ] Working with two matrices: add, multiply and solve `AX = B`
- [ ] Cofactors and the adjugate, as a second way to find the inverse

Maybe later:
- [ ] Steady states of Markov chains
- [ ] Matrices over the integers mod a prime

### Project setup
- [ ] Turn it into a cabal project
- [ ] Run the tests automatically on every push

### Website
- [ ] Small Haskell web server (Scotty) with one endpoint: matrix in, JSON report out
- [ ] Simple page with a matrix input grid
- [ ] Results displayed with proper maths formatting (KaTeX)
- [ ] Highlighted pivot cells in the RREF
- [ ] Step-by-step walkthrough, with the row operation shown next to each matrix
- [ ] Friendly error messages for invalid input
- [ ] Deploy somewhere public

## What I've learned so far

- Saving each row operation as data (a `Step` type) instead of just doing it. I can then use the same list to replay the steps, print them and work out the determinant.
- Using a pair to carry the matrix and the list of steps through a recursive function together.
- Using `Maybe` and `Either` for things that can go wrong. `1 % 0` crashes the program, so I check for it and return `Nothing` instead. `Either` is handy when I want to say what the problem was.
- Building bigger functions out of small ones. Reading a row is just splitting the line, parsing each piece and combining the results.
- How `IO` works, and why it helps to keep it separate. The parsing functions never touch the terminal, so they're easy to test and I can use them again for the website.
- Giving a function only some of its arguments. `askRow cols` is still waiting for a row number, so I can run it once for each row.
- Testing with random inputs. I don't know the right answer for a random matrix, so I test rules that should always be true, like `A × A⁻¹ = I`. My first property failed because the test was wrong, not the code.
- Type classes. Once I told Haskell how to add, multiply and divide my own complex number type, the row reduction code worked on it without changing the logic.

## Project layout

```
RowReduction.hs   Elementary Row operations, REF, RREF
MatrixOps.hs      Size validation, Determinant, Inverse, Rank, Nullity, Multiplication, Powers, Trace
Subspaces.hs      Bases for the column, row, null and left null spaces
Solve.hs          Solves Ax = b
LU.hs             LU decomposition
Checks.hs         Checks like symmetric, orthogonal and nilpotent
Complex.hs        Exact complex numbers
Parser.hs         Turns typed text into numbers, rows and sizes (pure)
Input.hs          Asks for the matrix in the terminal
Report.hs         The Report type, and analyse, which fills it in
Render.hs         Turns a Report into readable text (pure)
Main.hs           The program: reads a matrix and prints its report
Tests.hs          Hand-written tests
Properties.hs     QuickCheck tests on random matrices
README.md
```
