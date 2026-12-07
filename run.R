source("R/display.R")
source("R/statistics.R")
source("R/planning.R")
source("R/tables.R")
source("R/summary.R")

main <- analyse_matrices(read_matrices("data/matrices.csv"))
effects <- compare_effects(main)
plans <- plan_samples(main, target = .4)
ace_intervals <- read.csv("results/ace-bootstrap.csv")
ace_intervals <- ace_intervals[order(ace_intervals$ratio), ]

# The normal benchmark simulates covariance matrices from the reported summary statistics.
benchmark_results <- benchmark(main, draws = 2000L, seed = 20261023L)
summary <- make_summary(main, effects, plans, ace_intervals, benchmark_results)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
write_table(source_table(main), "corpus-sources")
write_table(corpus_overview_table(main), "corpus-summary")
write_table(reconstruction_table(main), "correlation-reconstructions")
write_table(effect_table(effects), "effect-ratios")
write_table(watson_table(summary$watson), "watson-contrasts")
write.csv(benchmark_results, "outputs/normal-benchmark.csv", row.names = FALSE)
yaml::write_yaml(summary, "outputs/summary.yml")

figure_dir <- "outputs/figures"
source("R/plots/contrast-signs.R")
source("R/plots/correlation-map.R")
source("R/plots/equal-sd-projection.R")
source("R/plots/effect-variance-ratios.R")
source("R/plots/ace-intervals.R")
