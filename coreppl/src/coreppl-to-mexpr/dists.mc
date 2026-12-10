-- Functions for converting between CorePPL distribution and MExpr
-- runtime distributions. The MExpr distributions are defined in the runtime file
-- common/dists.mc

include "../coreppl.mc"
include "mexpr/ast-builder.mc"
include "mlang/loader.mc"
include "inference-interface.mc"

lang TransformDistBase = MExprPPL
  -- Transforms TmDist and constant functions operating on distributions to
  -- their runtime representation.
  sem transformTmDist: InferenceSymEnv -> Expr -> Expr
  sem transformTmDist env =
  | TmDist t ->
    transformTmDistH (withInfo t.info) env (smap_Dist_Expr (transformTmDist env) t.dist)
  | tm & TmConst t -> transformDistConst tm env t.val
  | t -> t

  -- Extensible helper for `transformTmDist`. `transformTmDistH i dist` should
  -- transform distributions `dist`, where `i` sets the info of a term to the
  -- info of the TmDist from where this functions is called.
  sem transformTmDistH: (Expr -> Expr) -> InferenceSymEnv -> Dist -> Expr

  -- Transforms constant functions operating on distributions to their runtime
  -- representation.
  sem transformDistConst : Expr -> InferenceSymEnv -> Const -> Expr
  sem transformDistConst constTm env =
  | _ -> constTm
end

-- TODO(dlunde,2022-05-11): The common case where the user writes, e.g., assume
-- (Bernoulli x), can also be optimized to not create an intermediate record.
lang TransformDist = TransformDistBase + InferenceInterface

  sem transformDistConst constTm env =
  | c & (CDistEmpiricalSamples _
       | CDistEmpiricalDegenerate _
       | CDistEmpiricalNormConst _
       | CDistEmpiricalAcceptRate _
       | CDistExpectation _
       | CDistLogObserve _) ->
    withInfo (infoTm constTm) (appFromEnv env (getConstStringCode 0 c) [])

  -- TODO(larshum, 2022-10-12): This code assumes the MLang transformation
  -- performs name mangling as of writing. Therefore, it will break after we
  -- make the change.
  sem transformTmDistH i env =
  | DBernoulli { p = p } ->
    let cname = _getConExn "DistBernoulli" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("p", p)])))
  | DBeta { alpha = a, beta = b } ->
    let cname = _getConExn "DistBeta" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("alpha", a), ("beta", b)])))
  | DBinomial { n = n, theta = theta } ->
    let cname = _getConExn "DistBinomial" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("n", n), ("theta", theta)])))
  | DCategorical { p = p, base = base } ->
    let cname = _getConExn "DistCategorical" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("p", p), ("base", i (int_ base))])))
  | DChiSquare { nu = nu } ->
    let cname = _getConExn "DistChiSquare" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("nu", nu)])))
  | DDirichlet { a = a } ->
    let cname = _getConExn "DistDirichlet" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("a", a)])))
  | DEmpirical { samples = samples } ->
    i (appFromEnv {env with env = _getLangEnvExn "RuntimeDist" env.env} "constructDistEmpiricalHelper" [samples])
  | DExponential { beta = beta } ->
    let cname = _getConExn "DistExponential" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("beta", beta)])))
  | DGamma { k = k, rate = rate } ->
    let cname = _getConExn "DistGamma" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("shape", k), ("rate", rate)])))
  | DNormal { mu = mu, sigma = sigma } ->
    let cname = _getConExn "DistNormal" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("mu", mu), ("sigma", sigma)])))
  | DGeometric { p = p } ->
    let cname = _getConExn "DistGeometric" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("p", p)])))
  | DMultinomial { n = n, p = p } ->
    let cname = _getConExn "DistMultinomial" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("n", n), ("p", p)])))
  | DPoisson { lambda = lambda } ->
    let cname = _getConExn "DistPoisson" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("lambda", lambda)])))
  | DTreeInferenceCategorical { p = p , pairSets = pairSets} ->
    let cname = _getConExn "DistTreeInferenceCategorical" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("p", p), ("pairSets", pairSets)])))
  | DTruncatedExponential { rate = rate, upper = upper } ->
    let cname = _getConExn "DistTruncatedExponential" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("rate", rate), ("upper", upper)])))
  | DUniform { alpha = a, beta = b } ->
    let cname = _getConExn "DistUniform" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("alpha", a), ("beta", b)])))
  | DDiscreteRange { lower = lower, upper = upper } ->
    let cname = _getConExn "DistDiscreteRange" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("lower", lower), ("upper", upper)])))
  | DReciprocal { a = a, b = b } ->
    let cname = _getConExn "DistReciprocal" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname (i (autoty_record_ [("a", a), ("b", b)])))
  | DWiener { cps = cps, a = a } ->
    let cname = _getConExn "DistWiener" (_getLangEnvExn "RuntimeDist" env.env) in
    i (nconapp_ cname
        (i (autoty_record_ [("cps", if cps then i true_ else i false_), ("a", a)])))

  -- We need to replace occurrences of TyDist after transforming to MExpr
  -- distributions.
  sem replaceTyDist: InferenceSymEnv -> Expr -> Expr
  sem replaceTyDist env =
  | t & TmOpaque _ -> t
  | t ->
    let t = smap_Expr_Type (toRuntimeTyDist env) t in
    let t = smap_Expr_TypeLabel (toRuntimeTyDist env) t in
    let t = smap_Expr_Pat (replaceTyDistPat env) t in
    let t = smap_Expr_Expr (replaceTyDist env) t in
    withType (toRuntimeTyDist env (tyTm t)) t

  sem replaceTyDistDecl : InferenceSymEnv -> Decl -> Decl
  sem replaceTyDistDecl env =
  | d ->
    let d = smap_Decl_Expr (replaceTyDist env) d in
    let d = smap_Decl_Type (toRuntimeTyDist env) d in
    d

  sem toRuntimeTyDist : InferenceSymEnv -> Type -> Type
  sem toRuntimeTyDist env =
  | TyDist t ->
    -- let cname = _getTyConExn "RuntimeDistBase_Dist" env.env in
    let cname = _getTyConExn "Dist" env.env in
    TyApp {
      lhs = TyCon {ident = cname, info = t.info, data = tyunknown_},
      rhs = t.ty,
      info = t.info}
  | ty -> smap_Type_Type (toRuntimeTyDist env) ty

  sem replaceTyDistPat : InferenceSymEnv -> Pat -> Pat
  sem replaceTyDistPat env =
  | p ->
    let p = smap_Pat_Pat (replaceTyDistPat env) p in
    withTypePat (toRuntimeTyDist env (tyPat p)) p
end
