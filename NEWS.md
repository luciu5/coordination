# coordination 0.1.1.9006

- Use `pre = TRUE` for the state immediately before a counterfactual step and
  `pre = FALSE` for its outcome. Existing defaults are unchanged.

# coordination 0.1.1.9005

- Verify post-integration Grim Trigger payoffs using the active products.

# coordination 0.1.1.9004

- Check one-period deviation profits by independently optimizing each
  firm’s price while holding its rivals’ prices fixed.

# coordination 0.1.1.9003

- Compare MillerCoors price leadership with the published nested model.

# coordination 0.1.1.9002

- Consolidate ownership validation and check comparisons under mixed revenue retention.

# coordination 0.1.1.9001

- Add `compare()` for final predictions and within-model counterfactual changes.

# coordination 0.1.1

- Distinguish role simulation, incentive checks and full verification in the model registry.
- Use role_spec() with calibrate_model() for Stackelberg and core-fringe baselines. The original one-step constructors remain available.

- Explain the positive Logit magnitude in both role games and reject invalid fixed coefficients with a conversion example.
- Full Stackelberg equilibrium checks compare implicit prices and follower
  responses on demand, including on counterfactual paths.
- Promoted baselines now exclude exited products from retained-profit
  equations and carry forward the previous step's equilibrium diagnostics.
- Role games share numerical solvers and demand calculations. Price leadership
  reuses Bertrand punishment profits within each supermarkup search.
- Discover model capabilities with `coordination::supportedModels()` and check
  role games, paths, price leadership and Grim Trigger with `checkEquilibrium()`.
- The known-primitives solution and complete Grim Trigger table retain
  diagnostic metadata as subclasses of list and data.frame, respectively.
- Compare roles, cost savings and coalition coverage in four guides.

# coordination 0.1.0

- Price leadership now measures a level supermarkup over ordinary Bertrand
  prices, maximizes leader profit subject to portfolio incentives, and
  distinguishes supplied timing, common-factor calibration and bounds.
- Grim Trigger now holds rival prices fixed during deviation and checks weak
  portfolio incentives with product-specific discount factors.
- Grim Trigger recovers effective costs under the assumed historical coalition
  for direct and unified Bertrand fits. Historical recalibration requires
  original observations and equal retention across jointly priced products.
  Advanced markets preserve exits when evaluating incentives. Fully pooled
  Logit games without an outside option have no finite interior price.
  Grim Trigger excludes mixed Logit demand because
  a local portfolio response can reverse the reported incentive decision.
- Leadership calibration checks pre-merger quantity shares and reports observed
  and implied shares. Price diagnostics retain product labels and mark exits.
- Stackelberg diagnostics now follow the simulated ownership and cost scenario.
  Unsupported Stackelberg constructor and simulation arguments produce an error.
- Refit earlier leadership objects to use the corrected defaults and payoffs.
- Provide price-leadership, repeated-game, core-fringe and firm-level Stackelberg models extracted from the shared antitrust infrastructure.
- Expose supported Logit and CES Stackelberg multiplier APIs for downstream synthetic-market inversion.
- Validate ownership, retained profits, signed input rates and independent equilibrium conditions.
