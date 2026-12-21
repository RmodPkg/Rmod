
# Rmod <a href="https://rmodpkg.github.io/Rmoddocs/"><img src="man/figures/Rmod_hex_sticker.png" align="right" alt="" width="120" /></a>

<!-- badges: start -->

[![Rmod status
badge](https://rmodpkg.r-universe.dev/Rmod/badges/version)](https://rmodpkg.r-universe.dev/Rmod)
[![R-CMD-check](https://github.com/RmodPkg/Rmod/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/RmodPkg/Rmod/actions/workflows/R-CMD-check.yaml)
[![Windows-OpenMP-check](https://github.com/RmodPkg/Rmod/actions/workflows/windows-openmp.yaml/badge.svg)](https://github.com/RmodPkg/Rmod/actions/workflows/windows-openmp.yaml)
[![macOS-OpenMP-check](https://github.com/RmodPkg/Rmod/actions/workflows/macos-openmp.yaml/badge.svg)](https://github.com/RmodPkg/Rmod/actions/workflows/macos-openmp.yaml)
<!-- badges: end -->

The typical use case is solving dynamic economic models specified in a
plain-text Rmod file that defines model primitives, such as first-order
conditions and resource constraints. From this model file, Rmod
generates efficient code in pure R or hybrid R/C++ (via Rcpp) to solve
dynamic transition paths. Optionally, it can bundle this code into an R
package for repeated use.

## Installation

You can install Rmod like so:

<!-- 
# Install the latest release version
remotes::install_github("RmodPkg/Rmod@v0.3.0", dependencies = TRUE)
) -->

``` r
# Install the latest release version
install.packages(
  "Rmod",
  repos = c("https://rmodpkg.r-universe.dev", "https://cloud.r-project.org"),
  dependencies = TRUE)

# Install the current development version
remotes::install_github("RmodPkg/Rmod", dependencies = TRUE)
```

For dependencies and recommended packages see the `DESCRIPTION`
file.[^1] Compiling Rmod files using C++ requires a compiler with (at
least) C++17 support.[^2]

An (optional) [extension](https://github.com/RmodPkg/vscode-Rmod) for VS
Code and Positron is available in [Visual Studio
Marketplace](https://marketplace.visualstudio.com/items?itemName=RmodPkg.vscode-Rmod)
and [Open VSX](https://open-vsx.org/extension/RmodPkg/vscode-Rmod)
(search in-app for “Rmod”).

## An Example

The social planner problem of a simple Ramsey model[^3] is given by

$$U_t = \max_{C_t}~u(C_t) + \beta U_{t+1}~~\text{s.t.}$$

$$K_{t+1} = (1-\delta)K_t + Y(K_t) - C_t.$$

Using the following functional form assumptions $Y(K) = K^\alpha$ and
$u(C) = \ln(C),$ we can solve for the optimality condition (Euler
equation)

$$C_{t+1}/C_t = \beta(1 + \alpha K_{t+1}^{\alpha-1} - \delta).$$

This equation and the resource constraint characterize the solution to
our dynamic programming problem, which enter the model block of our
first `.Rmod` file, saved as `rbc_nolab.Rmod` with the following
content:

``` r
model:
  Cons:      Cons[tt+1]/Cons[tt] = betta*(1 + alpha*K[tt+1]^(alpha-1) - delta)
  K|predet:  K[tt+1] = (1-delta)*K[tt] + K[tt]^alpha - Cons[tt]

calib:
  betta = 0.99
  alpha = 1.0/3.0
  delta = 0.025

run:
  calib()         # calibrate model
  K[1] = K0*0.95  # some shock
  dynsolve()      # solve transition path between steady states
```

The `calib` block sets the parameter values and the (optional) `run`
block runs a simulation of a first shock, namely a destruction of 5% of
the capital stock.

The `Rmod` file can be compiled by opening `rbc_nolab.Rmod` in RStudio
or VS Code/Positron and clicking `Run Rmod` in the `Addins` (RStudio) or
`Rmod commands` (VS Code/Positron) drop-down menu. Alternatively, it can
be compiled by running

``` r
library(Rmod)

compileRmod("~/my_models/rbc_nolab.Rmod")
```

## Feature Highlights

### Implicit Calibration

Set parameter values implicitly by passing a condition instead of a
numeric value.

``` r
calib:
  # set delta such that the investment-to-output ratio is 25% in calibration
  delta: Inv0/Y0 = 0.25
  ...
```

Implicit calibration tends to make calibration more robust and less
dependent on good starting guesses as it makes it easier for Rmod to
partition the calibration system and convert it into a more sequential
problem.

### Native Support of Multi-Dimensional Variables

Multi-dimensional variables of arbitrary dimensions are supported
natively and can be used with a familiar syntax.

``` r
dim:
  i = 1:3
  j = 1:5
  a = 1:100

model:
  Y: Y[i, j, tt] = K[i, j, tt]^alpha[i] * L[i, j, tt]^(1 - alpha[i])
  ...
  A: A[1, tt] = 0
  A: A[a, tt] = (1 + r[tt]) * A[a-1, tt-1] + Sav[a, tt] | a = 2:100
  A_total: A_total[tt] = sum_i(A[a, tt], a) # sum over a
  ...
```

### Run-Time Conditionals

Rmod uses advanced symbolic and automatic differentiation via
third-party packages which allows using run-time conditionals.

``` r
model:
  X: X[tt] = if (!is.finite(rho)) X1[tt]^a * X2[tt]^(1-a) else
                (a*X1[tt]^(1/rho) + (1-a)*X2[tt]^(1/rho))^rho
  ...
  x: x[tt] = if (tt < 10) y[tt] else z[tt]
  ...
```

### User Functions

Users can define their own functions.

``` r
func:
  U   = function(Cons, L) ( if (sigC==1) log(Cons) else (Cons^(1-1/sigC)-1)/(1-1/sigC) ) -
                            psi*L^(1+sigL)/(1+sigL)
  U_C = partial(U, Cons)
  U_L = partial(U, L)
  ...
```

### Handles Integral Terms

Integrate natively over user-defined functions, such as partial
expectations. While integrals are computed numerically via Gauss-Kronrod
quadrature, derivatives of integral terms follow Leibniz’s rule without
relying on finite differences.

``` r
model:
  xe: xe[tt] = integrate(fxe, R[tt], Inf) / (1 - G(R[tt]))
  ...

func:
  g   = function(x) dlnorm(x, mu, sig)
  G   = function(x) plnorm(x, mu, sig)
  fxe = function(x) x * g(x)
  
```

### Some Sugar

Rmod comes with syntax highlighting for Rmod files for various editors
and `rmod` code chunks in Rmd files, an RStudio addin, a [VS Code
extension](https://github.com/RmodPkg/vscode-Rmod) and an AI skill.

<!-- github-only:start -->

<https://github.com/user-attachments/assets/7dea2456-a76e-4068-885a-3eb7a7af8991>

<!-- github-only:end -->

<!-- pkgdown-only:start
<video src="https://raw.githubusercontent.com/RmodPkg/RmodResources/main/rmod_github_demo_final.mp4" controls muted playsinline style="max-width: 100%;">
  Your browser can't play this video.
</video>
pkgdown-only:end -->

## Who is Rmod For …

… and how does Rmod compare to related toolboxes such as Dynare? Rmod
was started as a single-person effort mainly for personal use, by
someone who is happy to share. Consequently, Rmod comes with a much
narrower focus than a mature toolbox such as Dynare, for which perfect
foresight solvers are just one of several feature sets. The main reasons
for developing a custom toolbox were the following:

- Toolbox for **R/C++** (without the dependence on MATLAB)
- **Speed**: Rmod models compiled to C++ code are probably as fast as it
  gets
- **Refactorability**: Rmod creates human-readable R/C++ code that is
  easy to refactor and integrate into existing code bases
- **Multi-dimensional variables** are natively supported (no need to
  involve the pre-processor)
- Support for symbolic and **automatic differentiation**, both allowing
  for run-time conditional branching (i.e. **if-else** clauses in the
  model equations)
- **Robust calibration** with less dependence on good starting guesses

## Rmod’s Feature List

Rmod is still in continuous development and not all targeted features
have been fully implemented yet.

### The Current Status of Rmod’s Feature List

- [x] Base functionality
- [x] Symbolic and automatic differentiation
- [x] Inverted calibration system and calibration targets
- [x] Automatic partitioning of calibration into sequential subsystems
- [x] Compile Rmod files to (refactorable) C++
- [x] Build model packages
- [x] Pre-processor with macro functions
- [x] Run-time conditional branching
- [x] Occasionally binding constraints \[*experimental*\]
- [x] Stochastic shocks via extended path
- [x] Multi-dimensional variables
- [x] Asymmetric multi-dimensional variable definitions
- [x] Reduce functions for multi-dimensional variables
- [x] Handle integrals and partial expectations
- [x] Import from and export to Dynare (.mod \<=\> .Rmod) \[*basic*\]
- [x] Sugar: IDE plug-ins for VS Code and RStudio, syntax highlighting,
  AI skill

### Potential Future Features

- Estimation routines
- Automatic partitioning into model blocks for concurrent computation
- Finite horizon problems

## Documentation

Extensive documentation can be found
[here](https://rmodpkg.github.io/Rmoddocs/).

## License

All code is MIT-licensed (except for vim syntax highlighting support
which is GPL-2).

[^1]: Using `dependencies = TRUE` will in addition also install the
    dependencies listed in the `Suggests` field.

[^2]: Windows users should have Rtools installed.

[^3]: In this simple case the allocation will coincide with the
    decentralized solution.
