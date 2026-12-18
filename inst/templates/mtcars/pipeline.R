set.seed(1)
output <- pippy::run_pipeline(
    {
        raw <- load_dat(CONFIG$in_csv)
        clean <- wrangle_dat(raw, CONFIG$rows)
        plot <- plot_dat(clean, CONFIG$out_plot)
    },
    scenario = "production",
    scenario_default = "default" # included here but note that this is
                                 # also the default value for the argument.
)
