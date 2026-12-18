library(pippy)
dir <- create_skeleton_pipeline(dir = tempfile())
od <- setwd(dir)

library(pippy)
f <- tempfile()
dir <- tryCatch(
    create_skeleton_pipeline(f),
    error = function(cond) {
        unlink(f)
        stop("Unable to create pipeline skeleton.")
    }
)

if (requireNamespace("fs", quietly = TRUE)) {
    fs::dir_tree(dir)
} else {
    list.files(dir, all.files = TRUE, recursive = TRUE, no.. = TRUE)
}

set.seed(1)
out <- run_pipeline(
    {
        raw <- load_dat(CONFIG$in_csv)
        clean <- wrangle_dat(raw, CONFIG$rows)
        plot <- plot_dat(clean, CONFIG$out_plot)
    },
    scenario = c("default", "production"),
    scenario_default = "default" # included here but note that this is
                                 # also the default value for the argument.
)

set.seed(1)
out <- run_pipeline(
    {
        raw <- load_dat(CONFIG$in_csv)
        clean <- wrangle_dat(raw, CONFIG$rows)
        plot <- plot_dat(clean, CONFIG$out_plot)
    },
    scenario = c("default", "production"),
    scenario_default = "default",
    pipeline_dir = dir
)

str(out)
str(out$default$clean)
str(out$production$clean)
out$default$plot
out$production$plot

layout(matrix(c(1, 2), nrow = 1))
ylim <- c(0, max(out$production$clean$mpg) + 2)
plot(
    factor(out$default$clean$cyl), out$default$clean$mpg,
    ylim = ylim, xlab = "cyl", ylab = "mpg", main = "default"
)
plot(
    factor(out$production$clean$cyl), out$production$clean$mpg,
    ylim = ylim, xlab = "cyl", ylab = "mpg", main = "production"
)

cat(
    "\nproduction <- list(rows = 30)\n",
    file = "config.R",
    append = TRUE
)

cat(
    "\nproduction <- list(rows = 30)\n",
    file = file.path(dir, "config.R"),
    append = TRUE
)

set.seed(1)
out <- run_pipeline(
    {
        raw     <- load_dat(CONFIG$in_csv)
        clean   <- wrangle_dat(raw, CONFIG$rows)
        plot    <- plot_dat(clean, CONFIG$out_plot)
    },
    scenario = "production",
    scenario_default = "default"
)

set.seed(1)
out <- run_pipeline(
    {
        raw     <- load_dat(CONFIG$in_csv)
        clean   <- wrangle_dat(raw, CONFIG$rows)
        plot    <- plot_dat(clean, CONFIG$out_plot)
    },
    scenario = "production",
    scenario_default = "default",
    pipeline_dir = dir
)

load_pipeline_object("clean")

load_pipeline_object("clean", pipeline_dir = dir)

load_pipeline_object("clean", scenario = "default")

load_pipeline_object("clean", scenario = "default", pipeline_dir = dir)

setwd(od)

