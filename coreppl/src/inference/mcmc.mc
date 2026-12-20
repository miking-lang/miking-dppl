include "mlang/ast.mc"
include "mlang/ast-builder.mc"
include "../coreppl.mc"
include "../dist.mc"

lang AutoDriftKernel = Assume + DistAll
  sem generateKernels : Float -> Expr -> Expr
  sem generateKernels driftScale =
  | tm -> smap_Expr_Expr (generateKernels driftScale) tm
  | TmAssume (x & {driftKernel = None ()}) ->
    let dist = generateKernels driftScale x.dist in
    let res = chooseKernel driftScale dist in
    let assume = TmAssume {x with dist = res.distribution, driftKernel = Some res.driftKernelF} in
    bindall_ res.shared assume

  sem _defaultKernel : Float -> Expr -> {shared : [Decl], distribution : Expr, driftKernelF : Expr}
  sem _defaultKernel driftScale = | dist ->
    let distName = nameSym "dist" in
    let info = infoTm dist in
    { shared = [declWithInfo info (nulet_ distName dist)]
    , distribution = withInfo info (nvar_ distName)
    , driftKernelF = withInfo info (ulam_ "" (withInfo info (nvar_ distName)))
    }

  sem chooseKernel : Float -> Expr -> {shared : [Decl], distribution : Expr, driftKernelF : Expr}
  sem chooseKernel driftScale =
  | dist -> _defaultKernel driftScale dist
  | dist & TmDist x ->
    let xName = nameSym "x" in
    match chooseKernelDist (float_ driftScale) (nvar_ xName) x.dist with Some driftKernelF then
      { shared = []
      , distribution = dist
      , driftKernelF = withInfo x.info (nulam_ xName driftKernelF)
      }
    else _defaultKernel driftScale dist
  | TmDist (x & {dist = DCategorical args}) ->
    match
      match args.p with TmVar _ then ([], args.p) else
      let argName = nameSym "p" in
      ([nulet_ argName args.p], withInfo x.info (nvar_ argName))
    with (shared, p) in
    let prevName = nameSym "x" in
    let prevIdx = subi_ (nvar_ prevName) (int_ args.base) in
    let driftP = set_ p prevIdx (float_ 0.0) in
    let driftP = map_ (ulam_ "p" (divf_ (var_ "p") (subf_ (float_ 1.) (get_ p prevIdx)))) driftP in
    { shared = shared
    , distribution = TmDist {x with dist = DCategorical {args with p = p}}
    , driftKernelF = withInfo x.info (nulam_ prevName (dist_ (DCategorical {args with p = driftP})))
    }

  sem chooseKernelDist : Expr -> Expr -> Dist -> Option Expr
  sem chooseKernelDist driftScale x =
  | _ -> None ()

  | DBeta _ ->
    let dist = DBeta {alpha = mulf_ driftScale x, beta = mulf_ driftScale (subf_ (float_ 1.) x)} in
    Some (dist_ dist)

  -- | DBinomial _ ->
  --   let pBody = divf_ (subf_ x driftScale) x in
  --   let pName = nameSym "p" in
  --   let p = nvar_ pName in
  --   Some (bind_ (nulet_ pName pBody) (dist_ (DBinomial {n = ceilfi_ (divf_ x p), theta = p})))

  -- | DBernoulli _ ->

  | DDirichlet _ ->
    Some (dist_ (DDirichlet {a = map_ (ulam_ "x" (mulf_ driftScale (var_ "x"))) x}))

  | DExponential _ ->
    Some (dist_ (DUniform {alpha = divf_ x driftScale, beta = mulf_ x driftScale}))

  | DGamma _ ->
    Some (dist_ (DGamma {k = divf_ x driftScale, rate = divf_ (float_ 1.0) driftScale}))

  | DNormal _ ->
    Some (dist_ (DNormal {mu = x, sigma = driftScale}))

  -- | DMultinomial _ ->
  --   Some (dist_ (DMultinomial {n = ceilfi_ driftScale, p = map_ (divf_

  -- | DPoisson _ ->
  --   let pBody = divf_ (subf_ x driftScale) x in
  --   let pName = nameSym "p" in
  --   let p = nvar_ pName in
  --   Some (bind_ (nulet_ pName pBody) (dist_ (DBinomial {n = ceilfi_ (divf_ x p), theta = p})))

  | DUniform _ ->
    Some (dist_ (DUniform {alpha = subf_ x driftScale, beta = addf_ x driftScale}))

  | DReciprocal _ ->
    Some (dist_ (DReciprocal {a = subf_ x driftScale, b = addf_ x driftScale}))
end
