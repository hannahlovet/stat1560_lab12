#save daily simulation results
write.csv(results,
          "results/daily_results.csv",
          row.names = FALSE)

#save summary statistics
write.csv(summary_results,
          "results/summary_results.csv",
          row.names = FALSE)

#save confidence interval
write.csv(confidence_interval,
          "results/confidence_interval.csv",
          row.names = FALSE)

#save visualization
ggsave("results/placement_comparison.png",
       plot = placement_plot,
       width = 8,
       height = 5)
