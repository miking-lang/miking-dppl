include "bool.mc"
include "common.mc"

include "mi-stats::stats.mc"
include "ext/math-ext.mc"
include "math.mc"
include "seq.mc"
include "string.mc"
include "float.mc"

include "../runtime-common.dppl"
include "../runtime-dists.mc"

-- Any-type, used for traces
type Any = ()

-- In trace MCMC, the state is the accumulated weight, samples, and samples to
-- reuse.
type State = {

  -- The weight of the current execution
  weight: Ref Float,

  -- The trace and trace length counter
  trace: Ref [Any],
  traceLength: Ref Int,

  -- The previous trace and when to cut
  oldTrace: Ref [Any],
  cut: Ref Int

}

-- NOTE(dlunde,2022-05-23): The below implementation does not
-- work with ropes for some reason (segfaults). We must therefore use lists.
let emptyList = createList 0 (lam. ())

-- State (reused throughout inference)
let state = {
  weight = ref 0.,
  trace = ref emptyList,
  traceLength = ref 0,
  oldTrace = ref emptyList,
  cut = ref 0
}

-- Function to reset the state when doing a global update
let resetState : State -> () = lam state. (
  modref state.weight 0.;
  modref state.trace emptyList;
  modref state.traceLength 0;
  modref state.oldTrace emptyList;
  modref state.cut 0;
  ()
)

let updateWeight = lam v.
  let weight = state.weight in
  modref weight (addf (deref weight) v)

let sampleMH: all a. use RuntimeDistBase in Dist a -> a = lam dist.
  use RuntimeDist in
  let traceLength = deref state.traceLength in
  let cut = deref state.cut in
  let sample: Any =
    if lti traceLength cut then
      let r = deref state.oldTrace in
      let sample = head r in
      modref state.oldTrace (tail r);
      sample
    else unsafeCoerce (sample dist)
  in
  modref state.traceLength (addi (deref state.traceLength) 1);
  modref state.trace (cons sample (deref state.trace));
  unsafeCoerce sample

-- General inference algorithm for trace MCMC
let run : all a. Unknown -> (State -> a) -> use RuntimeDistBase in Dist a =
  lam config. lam model.
  use RuntimeDist in

    recursive let mh : [Float] -> [a] -> Int -> ([Float], [a]) =
      lam weights. lam samples. lam iter.
        if leqi iter 0 then (weights, samples)
        else
          let prevTraceLength = deref state.traceLength in
          -- print "prev trace length: "; printLn (int2string prevTraceLength);
          modref state.weight 0.;
          modref state.traceLength 0;
          -- mapReverse (lam val. dprint val; printLn "") (deref state.trace);
          -- printLn (int2string (length (reverse (deref state.trace))));
          modref state.oldTrace (reverse (deref state.trace));
          modref state.trace emptyList;
          -- print "trace length: "; printLn (int2string (deref state.traceLength));
          modref state.cut (discreteRangeSample 0 (subi prevTraceLength 1));
          -- print "cut: "; printLn (int2string (deref state.cut));

          let sample = model state in
          let weight = deref state.weight in
          -- printResFun ([weight],[sample]); printLn "------";
          let prevWeight = head weights in
          let prevSample = head samples in
          let traceLength = deref state.traceLength in
          let logMhAcceptProb =
            minf 0. (addf (subf weight prevWeight)
                          (subf (log (int2float prevTraceLength))
                                (log (int2float traceLength)))) in
          let iter = subi iter 1 in
          if bernoulliSample (exp logMhAcceptProb) then
            mcmcAccept ();
            mh (cons weight weights) (cons sample samples) iter
          else
            mh (cons prevWeight weights) (cons prevSample samples) iter
    in

  -- First sample -- call the model until we get a non-zero weight
  recursive let firstSample : (State -> a) -> State -> Int -> Int -> a =
    lam model. lam state. lam maxInitReSamp. lam i.
      let sample = model state in
      let weight = deref state.weight in
      if or (leqf weight (log 0.0)) (isNaN weight) then
        resetState state;
        (if eqi maxInitReSamp i then
          printErrorLn (join ["Unable to find a sample with positive probability in ", int2string (i), " iterations. Maybe try increasing the maximum number of attempts ?"]);
          -- printLn (join ["Try ", int2string i, " at sampling positive prob. sample. Sample weight: ", float2string (weight)]);
          exit 1
        else ());
        firstSample model state maxInitReSamp (addi i 1)
      else sample
    in

    let runs = config.iterations in

    -- Used to keep track of acceptance ratio
    mcmcAcceptInit ();

    -- First sample
    let sample = firstSample model state config.maxInitReSamp 1 in
    let weight = deref state.weight in
    let iter = subi runs 1 in

    (if eqi 0 (deref state.traceLength) then
       printErrorLn "This model appears to not have any `assume`s, which is a requirement for this inference method.";
       exit 1
     else ());

    -- Sample the rest
    let res = mh [weight] [sample] iter in

    -- Reverse to get the correct order
    let res = match res with (weights,samples) in
      (reverse weights, reverse samples)
    in

  -- Return
  constructDistEmpirical res.1 (create runs (lam. 1.))
    -- TODO(dlunde,2022-10-20): Add normconst
    (EmpMCMC { acceptRate = mcmcAcceptRate runs })
