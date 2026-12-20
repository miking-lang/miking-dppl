-- Runtime support for first-class distributions in coreppl-to-mexpr compiler.

include "basic-types.mc"
include "math.mc"
include "ext/math-ext.mc"
include "seq.mc"
include "map.mc"
include "float.mc"
include "mi-stats::stats.mc"

-- Weiner process
let wienerSample : () -> Float -> Float = lam.
  -- TODO(oerikss, 2024-03-20): We save the observed trace of the process in a
  -- map. This is ofcourse limiting in the sense that we need to keep the
  -- observed traces of all Wiener process in memory. In the futurue we want to
  -- store the trace to disk if it gets too big.

  -- Adapted from:
  -- https://github.com/lazyppl-team/lazyppl/blob/89f162641a27e2db3c8632f9ae32c33b78db5ea2/src/WienerDemo.lhs#L70
  let trace = ref (mapSingleton cmpf 0. 0.) in
  lam t.
    let tr = deref trace in
    mapFindOrElse
      (lam.
        let w =
          -- Brownian bridge: https://en.wikipedia.org/wiki/Brownian_bridge
          switch (mapFindLower t tr, mapFindUpper t tr)
          case (None _, None _) then
            error "impossible, trace should always be initialized with { 0 => 0 }"
          case (Some (t1, a), None _) then normalSample a (sqrt (subf t t1))
          case (None _, Some (t2, b)) then normalSample b (sqrt (subf t2 t))
          case (Some (t1, a), Some (t2, b)) then
            let mu =
              (addf
                 a
                 (mulf (subf t t1) (divf (subf b a) (subf t2 t1))))
            in
            let sigma =
              sqrt (divf (mulf (subf t2 t) (subf t t1)) (subf t2 t1))
            in
            normalSample mu sigma
          end
        in
        modref trace (mapInsert t w tr); w)
      t
      tr

-- Fast version of `wienerSample` that assumes the sampled Wiener realization is
-- evaluated at increasing positive times.
let wienerSampleUnsafe : () -> Float -> Float = lam.
  let state = ref (0., 0.) in
  lam t2.
    match deref state with (w, t1) in
    if eqf t2 t1 then w else
      let w = (normalSample w (sqrt (subf t2 t1))) in
      modref state (w, t2); w

-- Base interface
lang RuntimeDistBase
  syn Dist a =

  sem sample : all a. Dist a -> a

  sem expectation : all a. Dist a -> a

  sem logObserve : all a. Dist a -> (a -> Float)
end

  ------------------------------------------------------------------------------
  -- From there, and on any part of the code that involves distribution
  -- implementations, the distributions are sorted alphabetically
  -- by their names. It would be appreciated if you could keep it that way
  -- for future implementations
  ------------------------------------------------------------------------------

-- Elementary distributions
lang RuntimeDistElementary = RuntimeDistBase
  syn Dist a +=
  | DistBernoulli {p : Float}
  | DistBeta {alpha : Float, beta : Float}
  | DistBetaBinomial {n:Int, alpha: Float, beta: Float}
  | DistBinomial {n : Int, theta : Float}
  | DistCategorical {p : [Float], base : Int}
  | DistChiSquare {nu : Float}
  | DistDirichlet {a : [Float]}
  | DistExponential {beta : Float}
  | DistGamma {shape : Float, rate : Float}
  | DistNormal {mu : Float, sigma : Float}
  | DistGeometric {p : Float}
  | DistParetoType2 {mu : Float, lambda : Float, alpha : Float}
  | DistMultinomial {n : Int, p : [Float]}
  | DistNegBinomial {alpha : Float, beta : Float}
  | DistPoisson {lambda : Float}
  | DistTreeInferenceCategorical {p:[Float], pairSets: [[Int]]}
  | DistTruncatedExponential {rate : Float, upper : Float}
  | DistUniform {alpha : Float, beta : Float}
  | DistDiscreteRange {lower : Int, upper : Int}
  | DistReciprocal {a: Float, b: Float}
  | DistWiener {cps : Bool, a : ()}

  sem sample +=
  | DistBernoulli t -> unsafeCoerce (bernoulliSample t.p)
  | DistBeta t -> unsafeCoerce (betaSample t.alpha t.beta)
  | DistBetaBinomial t -> unsafeCoerce (betaBinomialSample t.n t.alpha t.beta)
  | DistBinomial t -> unsafeCoerce (binomialSample t.n t.theta)
  -- mi-stats' categorical is 1-based
  | DistCategorical t -> unsafeCoerce (addi (subi (categoricalSample t.p) 1) t.base)
  | DistChiSquare t -> unsafeCoerce (chiSquareSample t.nu)
  | DistDirichlet t -> unsafeCoerce (dirichletSample t.a)
  | DistExponential t -> unsafeCoerce (exponentialSample t.beta)
  | DistGamma t -> unsafeCoerce (gammaSample t.shape t.rate)
  | DistNormal t -> unsafeCoerce (normalSample t.mu t.sigma)
  | DistGeometric t -> unsafeCoerce (geometricSample t.p)
  | DistParetoType2 t -> unsafeCoerce (paretoType2Sample t.mu t.lambda t.alpha)
  | DistMultinomial t -> unsafeCoerce (multinomialSample t.p t.n)
  | DistNegBinomial t -> unsafeCoerce (negBinomialSample t.alpha t.beta)
  | DistPoisson t -> unsafeCoerce (poissonSample t.lambda)
  | DistTreeInferenceCategorical t -> unsafeCoerce (treeInferenceCategoricalSample t.p t.pairSets)
  | DistTruncatedExponential t ->
    if leqf t.upper 0. then error "upper bound in TruncatedExponential should be positive" else
    if leqf t.rate 0. then error "rate in TruncatedExponential should be positive" else
    -- Inverse transform sampling from truncated exponential CDF
    let p = subf 1. (exp (negf (mulf t.rate t.upper))) in
    let u = uniformSample 0. 1. in
    unsafeCoerce (divf (negf (log (subf 1. (mulf u p)))) t.rate)
  | DistUniform t -> unsafeCoerce (uniformSample t.alpha t.beta)
  | DistDiscreteRange t -> unsafeCoerce (discreteRangeSample t.lower t.upper)
  | DistReciprocal t -> unsafeCoerce (reciprocalSample t.a t.b)
  | DistWiener {cps = false, a = a} -> unsafeCoerce (wienerSample a)
  | DistWiener {cps = true, a = a} -> unsafeCoerce (let w = wienerSample a in lam k. lam x. k (w x))

  -- Expectation of primitive distributions over real values
  sem expectation +=
  | DistBernoulli t -> unsafeCoerce t.p
  | DistBeta t -> unsafeCoerce (divf t.alpha (addf t.alpha t.beta))
  | DistBinomial t -> unsafeCoerce (mulf t.theta (int2float t.n))
  | DistCategorical t ->
    error "expectation undefined for the categorical distribution"
  | DistChiSquare t -> unsafeCoerce t.nu
  | DistDirichlet t ->
    error "expectation undefined for the Dirichlet distribution"
  | DistExponential t -> unsafeCoerce (divf 1. t.beta)
  | DistGamma t -> unsafeCoerce (divf t.shape t.rate)
  | DistNormal t -> unsafeCoerce t.mu
  | DistGeometric t -> unsafeCoerce (divf (subf 1. t.p) t.p)
  | DistMultinomial t ->
    error "expectation undefined for the multinomial distribution"
  | DistPoisson t -> unsafeCoerce t.lambda
  | DistTruncatedExponential t ->
    if leqf t.upper 0. then error "upper bound in TruncatedExponential should be positive" else
    if leqf t.rate 0. then error "rate in TruncatedExponential should be positive" else
    let tail = exp (negf (mulf t.rate t.upper)) in
    unsafeCoerce
      (subf (divf 1. t.rate) (divf (mulf t.upper tail) (subf 1. tail)))
  | DistUniform t -> unsafeCoerce (divf (addf t.alpha t.beta) 2.)
  | DistDiscreteRange t -> unsafeCoerce (divf (int2float (addi t.lower t.upper)) 2.)
  | DistReciprocal t -> unsafeCoerce (divf (subf t.a t.b) (log (divf t.a t.b)))
  | DistWiener _ -> error "expectation undefined for the Wiener process"
  | DistTreeInferenceCategorical t -> error "expectation undefined for the tree inference categorical distribution"

  sem logObserve +=
  | DistBernoulli t -> unsafeCoerce (bernoulliLogPmf t.p)
  | DistBeta t -> unsafeCoerce (betaLogPdf t.alpha t.beta)
  | DistBetaBinomial t -> unsafeCoerce (betaBinomialLogPmf t.n t.alpha t.beta)
  | DistBinomial t -> unsafeCoerce (binomialLogPmf t.n t.theta)
  | DistCategorical t ->
    let f = categoricalLogPmf t.p in
    unsafeCoerce (lam x. f (addi (subi x t.base) 1))
  | DistChiSquare t -> unsafeCoerce (chiSquareLogPdf t.nu)
  | DistDirichlet t -> unsafeCoerce (dirichletLogPdf t.a)
  | DistExponential t -> unsafeCoerce (exponentialLogPdf t.beta)
  | DistGamma t -> unsafeCoerce (gammaLogPdf t.shape t.rate)
  | DistNormal t -> unsafeCoerce (normalLogPdf t.mu t.sigma)
  | DistGeometric t -> unsafeCoerce (geometricLogPmf t.p)
  | DistParetoType2 t -> unsafeCoerce (paretoType2LogPdf t.mu t.lambda t.alpha)
  | DistMultinomial t -> unsafeCoerce (multinomialLogPmf t.p t.n)
  | DistNegBinomial t -> unsafeCoerce (negBinomialLogPmf t.alpha t.beta)
  | DistPoisson t -> unsafeCoerce (poissonLogPmf t.lambda)
  | DistTreeInferenceCategorical t -> unsafeCoerce (treeInferenceCategoricalLogPmf t.p t.pairSets)
  | DistTruncatedExponential t ->
    if leqf t.upper 0. then error "upper bound in TruncatedExponential should be positive" else
    if leqf t.rate 0. then error "rate in TruncatedExponential should be positive" else
    let logNorm = log (subf 1. (exp (negf (mulf t.rate t.upper)))) in
    unsafeCoerce (lam x.
      if ltf x 0. then negf inf
      else if gtf x t.upper then negf inf
      else subf (subf (log t.rate) (mulf t.rate x)) logNorm)
  | DistUniform t -> unsafeCoerce (uniformLogPdf t.alpha t.beta)
  | DistDiscreteRange t -> unsafeCoerce (discreteRangeLogPmf t.lower t.upper)
  | DistReciprocal t -> unsafeCoerce (reciprocalLogPdf t.a t.b)
  | DistWiener _ -> error "logObserve undefined for the Wiener process"
end

-- Empirical distribution
lang RuntimeDistEmpirical = RuntimeDistBase
  syn Dist a +=
  | DistEmpirical {
      cumulativeWeights : [Float],
      logWeights : [Float],
      samples : [a],
      degenerate : Bool,

      -- NOTE(dlunde,2022-10-18): Monte Carlo inference often returns futher
      -- information (not only the samples). This field is used for this.
      extra : EmpiricalExtra
    }

  -- TODO(dlunde,2022-10-18): Would probably be nice to specify this per
  -- inference algorithm (in their respective subfolders)
  syn EmpiricalExtra =
  | EmpNorm { normConst: Float }
  | EmpMCMC { acceptRate: Float }

  sem constructDistEmpiricalHelper : all a. [(Float, a)] -> Dist a
  sem constructDistEmpiricalHelper =
  | samples ->
    match unzip samples with (logWeights, samples) in
    let extra = EmpNorm {normConst = 0.0} in
    constructDistEmpirical samples logWeights extra

  -- DistEmpirical should always be created via this function
  sem constructDistEmpirical : all a. [a] -> [Float] -> EmpiricalExtra -> Dist a
  sem constructDistEmpirical samples logWeights =
  | extra ->

    -- print "INPUT: "; printLn (strJoin "," (map float2string logWeights));

    let samples = toRope samples in
    let logWeights = toRope logWeights in

    -- Compute LSE
    let maxLogWeight = foldl (lam acc. lam lw. if geqf lw acc then lw else acc)
                         (negf inf) logWeights in

    let degenerate = eqf maxLogWeight (negf inf) in

    -- print "MAX: "; printLn (float2string maxLogWeight);
    let lse =
      addf maxLogWeight
        (log (foldl (lam acc. lam lw. addf acc (exp (subf lw maxLogWeight)))
                0. logWeights))
    in
    -- print "LSE: "; printLn (float2string lse);

    -- Normalize logweights (so that the new LSE = 0)
    let logWeights = map (lam lw. subf lw lse) logWeights in
    -- print "LOG-NORMALIZED: "; printLn (strJoin "," (map float2string logWeights));

    -- Computes cumulative (non-log) weights
    let f = lam acc. lam x.
      let acc = addf acc (exp x) in
      (acc, acc)
    in
    match mapAccumL f 0.0 logWeights with (_, cumulativeWeights) in
    -- print "CUMULATIVE NORMALIZED: "; printLn (strJoin "," (map float2string cumulativeWeights));

    -- NOTE(larshum, 2023-10-24): Apply a map to flatten the cumulative
    -- weights, to ensure accessing it (when sampling) is a constant-time
    -- operation.
    map (lam. ()) cumulativeWeights;

    DistEmpirical {
      cumulativeWeights = cumulativeWeights, logWeights = logWeights,
      degenerate = degenerate, samples = samples, extra = extra
    }

  sem empiricalSamples : all a. Dist a -> ([a], [Float])
  sem empiricalSamples =
  | DistEmpirical t -> (t.samples, t.logWeights)
  | _ -> ([], [])

  sem empiricalDegenerate : all a. Dist a -> Bool
  sem empiricalDegenerate =
  | DistEmpirical t -> t.degenerate
  | _ -> false

  sem empiricalNormConst : all a. Dist a -> Float
  sem empiricalNormConst =
  | DistEmpirical t ->
    match t.extra with EmpNorm { normConst = normConst } then normConst else nan
  | _ -> nan

  sem empiricalAcceptRate : all a. Dist a -> Float
  sem empiricalAcceptRate =
  | DistEmpirical t ->
    match t.extra with EmpMCMC { acceptRate = acceptRate }
    then acceptRate else nan
  | _ -> nan

  sem sample +=
  | DistEmpirical t ->
    -- NOTE(larshum, 2023-05-03): Sample by choosing a value in range [0, y)
    -- and finding the index of the maximal cumulative weight which is less
    -- than the chosen value. The sample at this index is returned. Note that
    -- we use the final cumulative weight rather than 1 for y, to prevent
    -- rounding errors from skewing the probability of the last sample.
    let x = uniformSample 0.0 (last t.cumulativeWeights) in

    -- NOTE(larshum, 2023-05-03): The sampled value 'x' cannot be greater than
    -- the last element of the sequence of cumulative weights, so we should
    -- always be able to find an index for which the comparison function
    -- returns a non-negative number.
    let cmp = lam y. if ltf (subf y x) 0.0 then negi 1 else 0 in
    match lowerBoundBinarySearch cmp t.cumulativeWeights with Some idx then
      unsafeCoerce (get t.samples idx)
    else
      error "Sampling from empirical distribution failed"

  sem expectationEmpiricalFloat : [Float] -> [Float] -> Float
  sem expectationEmpiricalFloat logWeights =| samples ->
    let weights = map exp logWeights in
    foldl addf 0. (zipWith mulf weights (unsafeCoerce samples))

  sem expectation +=
  | DistEmpirical t ->
    -- NOTE(oerikss, 2024-09-13): We assume that samples are floats. The
    -- type-system should reject expectation of distributions over other types.
    unsafeCoerce (expectationEmpiricalFloat t.logWeights (unsafeCoerce t.samples))

  sem logObserve +=
  -- TODO(dlunde,2022-10-18): Implement this?
  | DistEmpirical t -> error "Log observe not supported for empirical distribution"

  -- Creates an empirical distribution with a subsample of size n
  -- NOTE(vsenderov, 2024-03-28):
  -- The log-weights are not normalized here. First, normalization in the
  -- returned sub-sample from the program is not strictly desirable.
  -- In addition, as of now, constructDistEmpirical will normalize the weights,
  -- anyway.  For reference, with comments I show how to normalize the weights.
  sem constructDistEmpiricalSubsample : all a. Int -> [a] -> [Float] -> EmpiricalExtra -> Dist a
  sem constructDistEmpiricalSubsample n samples logWeights =
  | extra ->
    let d = constructDistEmpirical samples logWeights extra in
    let s = create n (lam. sample d) in
    -- without normalizing the sample weights
    let l = make n 0.0 in
    -- with normalizing
    --let w = negf (log (int2float n)) in
    --let l = make n w in
    constructDistEmpirical s l extra
end

lang RuntimeDist =
  RuntimeDistElementary +
  RuntimeDistEmpirical
end

type Dist a = use RuntimeDist in Dist a

-- We include the below definitions to produce non-mangled functions, which we
-- can refer to in the runtime handler without hard-coding the mangled prefix.
let distEmpiricalSamples : all a. use RuntimeDist in Dist a -> ([a], [Float]) =
  use RuntimeDist in
  empiricalSamples

let distEmpiricalDegenerate : all a. use RuntimeDist in Dist a -> Bool =
  use RuntimeDist in
  empiricalDegenerate

let distEmpiricalNormConst : all a. use RuntimeDist in Dist a -> Float =
  use RuntimeDist in
  empiricalNormConst

let distEmpiricalAcceptRate : all a. use RuntimeDist in Dist a -> Float =
  use RuntimeDist in
  empiricalAcceptRate

let sample : all a. use RuntimeDist in Dist a -> a =
  use RuntimeDist in
  sample

let expectation : all a. use RuntimeDist in Dist a -> a =
  use RuntimeDist in
  expectation

let logObserve : all a. use RuntimeDist in Dist a -> a -> Float =
  use RuntimeDist in
  logObserve

mexpr

let randomTimes = create 10 (lam. normalSample 0. 1.) in
let w = wienerSample () in
utest map w randomTimes with map w randomTimes in
utest map w randomTimes with map w randomTimes in
utest map w randomTimes with map w randomTimes in

let truncExp = use RuntimeDist in DistTruncatedExponential {rate = 2., upper = 3.} in
utest logObserve truncExp 0.3 with 0.09562900992890484 using eqfApprox 1e-12 in
utest expectation truncExp with 0.4925452650294662 using eqfApprox 1e-12 in

()
