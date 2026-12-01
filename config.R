# Run configuration: which analyses to run and how the model is fitted.
# Sourced by the scripts that use these settings

# Fit with iterative reweighting of the likelihood components (TRUE), or a
# single optimisation with the weights in the parameters (FALSE)
run_iterative <- TRUE

# Leave-one-out and jitter diagnostics. Slow, so off by default
run_leaveout <- FALSE
run_jitter <- FALSE

# Optimiser: relative convergence tolerance and maximum iterations
reltol <- 1e-10
maxit <- 2000

# Lower bound on the variance of the survey index residuals (log scale) in
# the iterative reweighting
cv_floor <- 0.01
