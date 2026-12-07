# nd_gras() / errors when a target has no source value of the same sign

    Code
      nd_gras(source = source, constraints = list(nd_gras_constraint(1, c(3, 1)),
      nd_gras_constraint(2, c(2, 2))))
    Condition
      Error in `nd_gras_check_reachable()`:
      ! Some targets of constraint 1 cannot be reached.
      x Unreachable location: [2].
      i The source has no value of the same sign as the target there.

# nd_gras() / warns when it does not converge

    Code
      result <- nd_gras(source = source, constraints = list(nd_gras_constraint(
        margin1, target1), nd_gras_constraint(margin2, target2)), max_iterations = 1)
    Condition
      Warning:
      `nd_gras()` did not converge within 1 iteration.

