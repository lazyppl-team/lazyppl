# <picture><source media="(prefers-color-scheme: dark)" srcset="https://lazyppl.org/brand/lockup-dark.svg"><img width="201" height="64" src="https://lazyppl.org/brand/lockup.svg" alt="LazyPPL"></picture>

[![Hackage](https://img.shields.io/hackage/v/lazyppl?color=0B9A9C)](https://hackage.haskell.org/package/lazyppl) [![CI](https://github.com/lazyppl-team/lazyppl/actions/workflows/ci.yml/badge.svg)](https://github.com/lazyppl-team/lazyppl/actions/workflows/ci.yml) [![license: MIT](https://img.shields.io/badge/license-MIT-0B9A9C)](https://github.com/lazyppl-team/lazyppl/blob/master/LICENSE) [![website: lazyppl.org](https://img.shields.io/badge/website-lazyppl.org-0B9A9C)](https://lazyppl.org) [![open in GitHub Codespaces](https://img.shields.io/badge/open%20in-Codespaces-0B9A9C?logo=github)](https://codespaces.new/lazyppl-team/lazyppl)

LazyPPL is a Haskell library for Bayesian probabilistic programming, drawing on the fact that lazy data structures are a natural idiom for programming with infinite-dimensional Bayesian methods such as Poisson/Gaussian/Dirichlet processes.

The crucial semantic idea, inspired by developments in synthetic probability theory, is to work with two separate monads: an affine monad of probability, which supports laziness, and a commutative, non-affine monad of measures, which does not. This gives a Metropolis-Hastings implementation that works with lazy programs.

The main LazyPPL modules are on [Hackage](https://hackage.haskell.org/package/lazyppl) and [Stackage](https://www.stackage.org/package/lazyppl). Various worked examples in literate Haskell are at [https://lazyppl.org](https://lazyppl.org).

Laziness lets us specify non-parametric models cleanly: processes or infinite-dimensional functions only have their finite explored portion materialised. We have first-class

* stochastic memoization: `memoize :: (a -> Prob b) -> Prob (a -> b)`
* Gaussian processes: `wiener :: Prob (Double -> Double)`
* point processes: `poissonPP :: Double -> Double -> Prob [Double]` (in the example demos)
* Dirichlet processes: `dp :: Double -> Prob a -> Prob (Prob a)`

## Regression with a Wiener process prior

From [WienerDemo](https://lazyppl.org/examples/WienerDemo/):

```haskell
dataset :: [(Double, Double)]
dataset = [(0,0.6), (1, 0.7), (2,1.2), (3,3.2), (4,6.8), (5, 8.2), (6,8.4)]

example :: Meas (Double -> Double)
example = do g <- sample wiener
             a <- sample $ normal 0 3
             let f x = a + 2 * (g x)
             forM_ dataset (\(x,y) -> scoreLog $ Exp $ normalLogPdf (f x) 0.3 y)
             return f
```

<picture><source media="(prefers-color-scheme: dark)" srcset="docs/images/wiener-full-dark.svg"><img src="docs/images/wiener-full-light.svg" alt="Wiener process regression"></picture>

<picture><source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/lazyppl-team/lazyppl/master/docs/vhs/repl-dark.gif"><img src="https://raw.githubusercontent.com/lazyppl-team/lazyppl/master/docs/vhs/repl.gif" alt="LazyPPL in a REPL"></picture>

Sampling a posterior mean in the REPL.

## Quick reference

From [LazyPPL](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html):

| Name | Type | Description |
|---|---|---|
| [`Tree`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#t:Tree) | `data Tree` | A `Tree` here is a lazy, infinitely wide and infinitely deep rose tree, labelled by Doubles. |
| [`Prob`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#t:Prob) | `newtype Prob a` | A probability distribution over a is a function `Tree -> a`. |
| [`Meas`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#t:Meas) | `newtype Meas a` | An unnormalized measure is represented by a probability distribution over pairs of a weight and a result. |
| [`uniform`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:uniform) | `Prob Double` | A uniform sample from the open interval (0,1) is a building block for probability distributions. |
| [`sample`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:sample) | `Prob a -> Meas a` | Regard a probability measure as an unnormalized measure. |
| [`score`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:score) | `Double -> Meas ()` | A one point measure with a given score (or weight, or mass, or likelihood), which should be a non-negative real number. |
| [`scoreLog`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:scoreLog) | `Log Double -> Meas ()` | `score` with the weight given by its natural logarithm, so the weight may exceed the range of `Double`. |
| [`scoreProductLog`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:scoreProductLog) | `Product (Log Double) -> Meas ()` | `scoreLog` with the weight wrapped in `Product`, the form in which `Meas` accumulates weights. |
| [`mh`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:mh) | `Double -> Meas a -> IO [(a, Product (Log Double))]` | Produce a stream of samples, using Metropolis Hastings simulation. |
| [`mhirreducible`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:mhirreducible) | `Double -> Double -> Meas a -> IO [(a, Product (Log Double))]` | Irreducible form of `mh`. |
| [`weightedsamples`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:weightedsamples) | `Meas a -> IO [(a, Log Double)]` | Runs an unnormalized measure and gets out a stream of (result,weight) pairs. |
| [`wis`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:wis) | `Int -> Meas a -> IO [a]` | Weighted importance sampling first draws n weighted samples, and then samples a stream of results from that, regarded as an empirical distribution. |
| [`every`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:every) | `Int -> [a] -> [a]` | Useful function which thins out a stream of results, as is common in Markov Chain Monte Carlo simulation. |
| [`randomTree`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:randomTree) | `RandomGen g => g -> Tree` | Generate a tree with labels drawn uniformly from the open interval (0,1). |
| [`runProb`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL.html#v:runProb) | `Prob a -> Tree -> a` | `runProb` runs a probability deterministically, given a source of randomness. |

From [LazyPPL.Distributions](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html):

| Name | Type | Description |
|---|---|---|
| [`normal`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:normal) | `Double -> Double -> Prob Double` | Normal distribution |
| [`exponential`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:exponential) | `Double -> Prob Double` | Exponential distribution |
| [`gamma`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:gamma) | `Double -> Double -> Prob Double` | Gamma distribution |
| [`beta`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:beta) | `Double -> Double -> Prob Double` | Beta distribution |
| [`poisson`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:poisson) | `Double -> Prob Integer` | Poisson distribution. |
| [`dirichlet`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:dirichlet) | `[Double] -> Prob [Double]` | Dirichlet distribution |
| [`uniformbounded`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:uniformbounded) | `Double -> Double -> Prob Double` | Continuous uniform distribution on a bounded interval |
| [`bernoulli`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:bernoulli) | `Double -> Prob Bool` | Bernoulli distribution |
| [`uniformdiscrete`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:uniformdiscrete) | `Int -> Prob Int` | Discrete uniform distribution on [0, ..., n-1] |
| [`categorical`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:categorical) | `[Double] -> Prob Int` | Categorical distribution: Takes a list of k numbers that sum to 1, and returns a random number between 0 and (k-1), weighted accordingly. |
| [`iid`](https://hackage.haskell.org/package/lazyppl/docs/LazyPPL-Distributions.html#v:iid) | `Prob a -> Prob [a]` | Returns an infinite stream of samples from the given distribution. |

## Examples

* [`WienerDemo`](https://lazyppl.org/examples/WienerDemo/) ([`lhs`](examples/models/WienerDemo.lhs)) is a simple implementation of regression using a Wiener process. Via maintaining a hidden table of previous calls, it appears to be a bona fide random function ℝ → ℝ constructed lazily. Some values are sampled during simulation, others during plotting.

* [`RegressionDemo`](https://lazyppl.org/examples/RegressionDemo/) ([`lhs`](examples/models/RegressionDemo.lhs)) demonstrates piecewise linear regression. The change points are drawn from a lazy Poisson process.

![Poisson-split piecewise linear regression](https://lazyppl.org/images/regression-piecewise-reg.svg)

* [`Clustering`](https://lazyppl.org/examples/ClusteringDemo/) ([`lhs`](examples/models/ClusteringDemo.lhs)) contains some simple clustering examples, where the number of clusters is unknown. Stick-breaking is lazy, and we use stochastic memoization.

![Dirichlet process clustering](https://lazyppl.org/images/clustering-map.svg)

* [`ProgramInduction`](https://lazyppl.org/examples/ProgramInductionDemo/) ([`lhs`](examples/models/ProgramInductionDemo.lhs)) is a simple example of program induction over an arithmetic language. Random expressions are represented as an infinite forest with a finite path through it.

<picture><source media="(prefers-color-scheme: dark)" srcset="docs/images/program-full-dark.svg"><img src="docs/images/program-full-light.svg" alt="Program induction"></picture>

* Feature extraction via the [Indian Buffet Process](examples/models/AdditiveClustering.hs), and relation inference via the [Mondrian Process](examples/models/MondrianExample.hs) and a Chinese-Restaurant-Process-based [Infinite Relational Model](examples/models/IrmTest.hs).


## Library

* [`LazyPPL.hs`](src/LazyPPL.hs) provides the core monads and inference. `Prob` is an affine monad of probability measures. `Meas` is a non-affine monad of unnormalised measures with `sample` and `score`. The Metropolis-Hastings algorithm `mh` takes a probability `p` of changing any given site of the rose tree of random seeds. Setting `p=1/num_sites` approximates single-site MH and `p=1` recovers multi-site MH. We can't compute the number of active sites without forcing more of the lazy tree, so we use this `p`-parameterised form. A second algorithm, `mh1` in [`lazyppl-singlesite`](singlesite/), implements a single-site proposal kernel by inspecting the Haskell heap.
* [`LazyPPL/Distributions.hs`](src/LazyPPL/Distributions.hs) and `LazyPPL/Distributions/*` provide common distributions and abstract types capturing exchangeability. For example, `newCustomer :: Restaurant -> Prob Table` for the Chinese Restaurant Process ([`DirichletP.hs`](src/LazyPPL/Distributions/DirichletP.hs)) and `Restaurant -> Prob [Dish]` for the Indian Buffet Process ([`IBP.hs`](src/LazyPPL/Distributions/IBP.hs)).


## Installation

Build with Cabal: [install GHCup](https://www.haskell.org/ghcup/install/) for GHC 9.14.1 and Cabal 3.18.2.0, then `cabal update` and `cabal build` in the repo root. First build takes a few minutes.

Run a demo: `cabal run -fdemos wiener-exe` (or `regression-exe`, `clustering-exe`, etc.), or explore in the REPL with `cabal repl lib:lazyppl`.

The library is pure Haskell and needs no LAPACK or BLAS installation. The plotting demos use the `matplotlib` Haskell wrapper, which calls into Python: `sudo apt-get install -y --no-install-recommends python3-matplotlib python3-numpy python3-scipy python-is-python3`.

To try lazyppl in your browser without installing anything, open it in [GitHub Codespaces](https://codespaces.new/lazyppl-team/lazyppl). This opens a ready-to-use VS Code environment with GHC and Cabal already in place.


## Writing your own probabilistic models

Under `executables:` in `examples/package.yaml`, add a stanza and run `hpack examples` (0.39.6) to regenerate `examples/lazyppl-examples.cabal`:

```yaml
executables:
  # ...
  mymodel-exe:
    main:                MyModel.hs
    source-dirs:         models
    ghc-options:
    - -threaded
    - -rtsopts
    - -with-rtsopts=-N
    - -main-is MyModel
    dependencies:
    - lazyppl
```

Run with `cabal run mymodel-exe`, or open in the REPL: `cabal repl exe:mymodel-exe`.
