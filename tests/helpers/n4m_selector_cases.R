n4m_selector_cases <- function() {
  cases <- list(
  selection.wvc_threshold = list(),
  selection.wvc = list(top_k = 5L, normalize = FALSE),
  selection.stability = list(top_k = 5L, n_runs = 12L, seed = 7L),
  selection.cars = list(n_runs = 8L, seed = 7L),
  selection.interval_select = list(interval_width = 3L, interval_step = 1L),
  selection.random_frog = list(n_iterations = 12L, initial_size = 3L, top_k = 5L, seed = 7L),
  selection.spa = list(profile = "auswahl_0_9", top_k = 5L),
  selection.variable_select = list(top_k = 5L),
  selection.t2 = list(alpha_thresholds = c(0.1, 0.3, 0.5)),
  selection.bipls = list(n_intervals = 4L),
  selection.bve = list(seed = 7L),
  selection.emcuve = list(noise_features = 12L, noise_seed = 7L, n_ensembles = 3L),
  selection.enpls_fs = list(top_k = 5L, n_runs = 12L),
  selection.ga = list(profile = "plsvarsel", generations = 3L, genalg_population_size = 8L),
  selection.ipw = list(n_iterations = 3L),
  selection.irf = list(n_iterations = 8L, initial_intervals = 3L, window_size = 3L),
  selection.pso = list(n_swarm = 8L, n_iterations = 5L),
  selection.randomization = list(n_permutations = 20L, alpha = 0.5),
  selection.rep = list(n_repeats = 3L),
  selection.scars = list(n_loops = 5L, n_monte_carlo = 8L),
  selection.shaving = list(n_segments = 4L),
  selection.sipls = list(interval_width = 3L, combination_size = 2L),
  selection.swpa_pls = list(n_runs = 44L, window_size = 3L, alpha = 0.1),
  selection.uve = list(noise_features = 12L, noise_seed = 7L),
  selection.vip_spa = list(vip_threshold = 0.3),
  selection.vissa = list(n_submodels = 12L, ratio = 0.5),
  selection.st = list(shrink = c(0.1, 0.5, 0.8))
)
  for (method in names(cases))
    if ("n_components" %in% names(formals(n4m::n4m_constructor(method))))
      cases[[method]]$n_components <- 2L
  cases
}
