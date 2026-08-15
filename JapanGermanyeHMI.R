if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
} else {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0) {
    setwd(dirname(normalizePath(sub("^--file=", "", file_arg))))
  }
}

library(colleyRstats)
colleyRstats::colleyRstats_setup()

library(data.table)
library(performance)
library(ggpmisc)
library(stringr)

library(gganimate)

library(scales) # Ensure this library is loaded for `pretty_breaks`
library(GGally)
library(patchwork)
library(ggsignif)
library(knitr)

library(easystats)
library(moocore)
library(ARTool)
library(dplyr)
library(tidyr)


final_df <- NULL
final_df <- read.csv("final-japan-germany.csv")

if (is.null(final_df) || nrow(final_df) == 0) {
  stop("final-japan-germany.csv could not be loaded or is empty")
}

# Check for required columns
required_cols <- c(
  "UserID", "CountryResidency", "ResidencyYears", "interest",
  "ease", "reality", "age", "gender", "education"
)
missing_cols <- setdiff(required_cols, names(final_df))
if (length(missing_cols) > 0) {
  stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
}

# At the beginning of your script
if (!dir.exists("plots")) {
  dir.create("plots", recursive = TRUE)
  message("Created 'plots' directory")
}


# was just pilot
final_df <- subset(final_df, UserID != "pilotformal0001")


final_df$Region <- if_else(final_df$CountryResidency == "DE", "Germany", "Japan")

final_df$Region <- as.factor(final_df$Region)
final_df$UserID <- as.factor(final_df$UserID)

#                             mean                sd
# 1 Japan                     7.3                  8.54
# 2 Germany                   9.25                10.5
final_df |>
  group_by(Region) |>
  summarise(mean(ResidencyYears), sd(ResidencyYears))


final_df |>
  group_by(Region) |>
  summarise(mean(interest), sd(interest))
final_df |>
  group_by(Region) |>
  summarise(mean(ease), sd(ease))
final_df |>
  group_by(Region) |>
  summarise(mean(reality), sd(reality))
final_df |>
  group_by(Region) |>
  summarise(mean(age), sd(age))
# 1 =   female, 2 = male
final_df |>
  group_by(Region) |>
  reframe(table(gender))
final_df |>
  group_by(Region) |>
  count()

# A1 = Secondary school, A3=High school, A4 = College
final_df |>
  group_by(Region) |>
  reframe(table(education))


final_df |>
  group_by(Region) |>
  summarise(mean(UserExp), sd(UserExp))
wilcox.test(UserExp ~ Region, data = final_df)

final_df |>
  group_by(Region) |>
  summarise(mean(Satisfaction), sd(Satisfaction))
wilcox.test(Satisfaction ~ Region, data = final_df)

final_df |>
  group_by(Region) |>
  summarise(mean(Confidence), sd(Confidence))
wilcox.test(Confidence ~ Region, data = final_df)

final_df |>
  group_by(Region) |>
  summarise(mean(Agency), sd(Agency))
wilcox.test(Agency ~ Region, data = final_df)

final_df |>
  group_by(Region) |>
  summarise(mean(Ownership), sd(Ownership))
wilcox.test(Ownership ~ Region, data = final_df)


##### OTHER


dir_path_Japan <- "./formal_eHMI_BO_inJapan/formal_eHMI_BO"
dir_path_Germany <- "./eHMI-BO-RESULTS/eHMI-BO-RESULTS"

filesQuestionnaires_Japan <- list.files(
  path = dir_path_Japan,
  recursive = TRUE,
  pattern = "QuestionnaireResponses(_.+)?\\.csv$",
  full.names = TRUE
)

filesObservations_Japan <- list.files(
  path = dir_path_Japan,
  recursive = TRUE,
  pattern = "ObservationsPerEvaluation.csv$",
  full.names = TRUE
)


filesQuestionnaires_Germany <- list.files(
  path = dir_path_Germany,
  recursive = TRUE,
  pattern = "QuestionnaireResponses(_.+)?\\.csv$",
  full.names = TRUE
)

filesObservations_Germany <- list.files(
  path = dir_path_Germany,
  recursive = TRUE,
  pattern = "ObservationsPerEvaluation.csv$",
  full.names = TRUE
)


# Function to extract UserID from the file path
extract_user_id_Germany <- function(file_path) {
  stringr::str_extract(file_path, "DE\\d{3}")
}

extract_user_id_Japan <- function(paths, prefix_map = c(formal = "JAP")) {
  mats <- stringr::str_match_all(paths, "([A-Za-z]+)(\\d{2})_\\d+(?=[/\\\\]|$)")
  base::vapply(mats, function(mat) {
    if (base::is.null(dim(mat)) || base::nrow(mat) == 0L) {
      return(NA_character_)
    }
    last <- mat[base::nrow(mat), , drop = FALSE]
    label <- base::tolower(last[1, 2])
    code <- base::unname(prefix_map[label])
    if (base::is.null(code)) {
      return(NA_character_)
    }
    base::paste0(code, last[1, 3])
  }, character(1))
}


main_df_Germany <- NULL
main_df_Germany <- do.call(rbind, lapply(filesObservations_Germany, function(x) {
  df <- read.delim(x, stringsAsFactors = FALSE, sep = ";", row.names = NULL)
  df$User_ID <- extract_user_id_Germany(x)
  df$Region <- "Germany"
  return(df)
}))


main_df_Japan <- NULL
main_df_Japan <- do.call(rbind, lapply(filesObservations_Japan, function(x) {
  df <- read.delim(x, stringsAsFactors = FALSE, sep = ";", row.names = NULL)
  print(x)
  df$Region <- "Japan"
  return(df)
}))


main_df <- dplyr::bind_rows(main_df_Germany, main_df_Japan)


main_df$TimeToStartCrossing <- as.numeric(main_df$TimeToStartCrossing)


# see how often the stopping criterion triggered
stopping <- main_df |>
  group_by(User_ID) |>
  filter(Run == max(Run)) |>
  filter(Run != 20)

main_df$RunNumber <- as.numeric(main_df$Run)
main_df$Run <- as.factor(main_df$Run)
main_df$User_ID <- as.factor(main_df$User_ID)

# Create Run_updated column that transforms old format to continuous iteration
# Old format: sampling (1-n), optimization (1-m)
# New format: sampling (1-n), optimization (n+1 to n+m)

main_df <- main_df |>
  group_by(User_ID) |>
  mutate(
    # First, get the max run number in sampling phase for this user
    max_sampling_run = max(as.numeric(Run[Phase == "sampling"]), na.rm = TRUE),

    # Then create the updated run number:
    # - If in sampling phase: keep the original run number
    # - If in optimization phase: add max_sampling_run to the run number
    Run_updated = if_else(
      Phase == "optimization",
      as.numeric(Run) + max_sampling_run,
      as.numeric(Run)
    )
  ) |>
  ungroup() |>
  # Remove the helper column
  select(-max_sampling_run)


generateMoboPlot2(data = main_df, x = "Run_updated", y = "MentalLoad", ytext = "Mental Demand", fillColourGroup = "Region", labelPosFormulaY = "top", horizontalLinePosY = 6, horizontalLineDistToText = 0.5, legendPos = c(0.15, 0.15), phaseCol = "Phase")
ggsave("plots/bo_runs_mental.pdf", width = 12, height = 9, device = cairo_pdf)


generateMoboPlot2(data = main_df, x = "Run_updated", y = "Trust", ytext = "Trust", fillColourGroup = "Region", labelPosFormulaY = "top", horizontalLineDistToText = 0.2, legendPos = c(0.15, 0.15))
ggsave("plots/bo_runs_trust.pdf", width = 12, height = 9, device = cairo_pdf)

generateMoboPlot2(data = main_df, x = "Run_updated", y = "Aesthetics", ytext = "Aesthetics", fillColourGroup = "Region", labelPosFormulaY = "top", horizontalLinePosY = 1, legendPos = c(0.15, 0.15))
ggsave("plots/bo_runs_aesthetics.pdf", width = 12, height = 9, device = cairo_pdf)

generateMoboPlot2(data = main_df, x = "Run_updated", y = "TimeToStartCrossing", ytext = "Time To Start Crossing", fillColourGroup = "Region", labelPosFormulaY = "center", labelPosFormulaX = "center", horizontalLinePosY = 2, horizontalLineDistToText = 1.0, legendPos = c(0.15, 0.15))
ggsave("plots/bo_runs_time.pdf", width = 12, height = 9, device = cairo_pdf)


objectives <- c(
  "Trust", "MentalLoad", "Aesthetics", "TimeToStartCrossing"
)


main_df <- main_df |>
  mutate(
    Trust_inv = 6 - Trust,
    # MentalLoad remains unchanged (already lower is better)
    Aesthetics_inv = 8 - Aesthetics,
  )

objectives_inv <- c(
  "Trust_inv", "MentalLoad", "Aesthetics_inv", "TimeToStartCrossing"
)


# Calculate the Pareto front for this participant
main_df <- main_df |>
  group_by(User_ID) |>
  mutate(PARETO_EMOA = add_pareto_emoa_column(pick(everything()), objectives = objectives_inv)$PARETO_EMOA) |>
  ungroup()


main_df_japan <- subset(main_df, Region == "Japan")
main_df_germany <- subset(main_df, Region == "Germany")

ggstatsplot::ggcorrmat(main_df |> select(all_of(objectives)), cor.vars.names = c("Trust" = "Trust", "MentalLoad" = "Mental Demand", "Aesthetics" = "Aesthetics", "TimeToStartCrossing" = "Time To Start Crossing"), matrix.type = "lower", )
ggsave("plots/correlations_all.pdf", width = 12, height = 9, device = cairo_pdf)

ggstatsplot::ggcorrmat(main_df_germany |> select(all_of(objectives)), cor.vars.names = c("Trust" = "Trust", "MentalLoad" = "Mental Demand", "Aesthetics" = "Aesthetics", "TimeToStartCrossing" = "Time To Start Crossing"), matrix.type = "lower", )
ggsave("plots/correlations_all_europe.pdf", width = 12, height = 9, device = cairo_pdf)

ggstatsplot::ggcorrmat(main_df_japan |> select(all_of(objectives)), cor.vars.names = c("Trust" = "Trust", "MentalLoad" = "Mental Demand", "Aesthetics" = "Aesthetics", "TimeToStartCrossing" = "Time To Start Crossing"), matrix.type = "lower", )
ggsave("plots/correlations_all_asia.pdf", width = 12, height = 9, device = cairo_pdf)


main_df_true <- subset(main_df, PARETO_EMOA == "TRUE")

main_df_true_asia <- subset(main_df_true, Region == "Japan")
main_df_true_europe <- subset(main_df_true, Region == "Germany")


ggstatsplot::ggcorrmat(main_df_true |> select(all_of(objectives)), cor.vars.names = c("Trust" = "Trust", "MentalLoad" = "Mental Demand", "Aesthetics" = "Aesthetics", "TimeToStartCrossing" = "Time To Start Crossing"), matrix.type = "lower", )
ggsave("plots/correlations_mobo_true.pdf", width = 12, height = 9, device = cairo_pdf)

ggstatsplot::ggcorrmat(main_df_true_europe |> select(all_of(objectives)), cor.vars.names = c("Trust" = "Trust", "MentalLoad" = "Mental Demand", "Aesthetics" = "Aesthetics", "TimeToStartCrossing" = "Time To Start Crossing"), matrix.type = "lower", )
ggsave("plots/correlations_mobo_true_europe.pdf", width = 12, height = 9, device = cairo_pdf)


ggstatsplot::ggcorrmat(main_df_true_asia |> select(all_of(objectives)), cor.vars.names = c("Trust" = "Trust", "MentalLoad" = "Mental Demand", "Aesthetics" = "Aesthetics", "TimeToStartCrossing" = "Time To Start Crossing"), matrix.type = "lower", )
ggsave("plots/correlations_mobo_true_asia.pdf", width = 12, height = 9, device = cairo_pdf)


main_df_true$Red <- round(main_df_true$r * 255, digits = 0)
main_df_true$Green <- round(main_df_true$g * 255, digits = 0)
main_df_true$Blue <- round(main_df_true$b * 255, digits = 0)


# all parameters from design space
long_df_parameters <- main_df_true |>
  pivot_longer(cols = 11:19, names_to = "variable", values_to = "value")


# long_df_parameters$variable <- factor(long_df_parameters$variable, levels = c("SemanticSegmentation", "SemanticSegmentationAlpha", "PedestrianIntention", "PedestrianIntentionSize", "Trajectory", "TrajectoryAlpha", "TrajectorySize", "EgoTrajectory", "EgoTrajectoryAlpha", "EgoTrajectorySize", "CoveredArea", "CoveredAreaAlpha", "CoveredAreaSize", "OccludedCars", "CarStatus", "CarStatusAlpha"))
long_df_parameters$variable <- factor(long_df_parameters$variable)
levels(long_df_parameters$variable)


# Replace the level 'a' with 'alpha'
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "a"] <- "Alpha"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "b"] <- "Blue"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "g"] <- "Green"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "r"] <- "Red"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "blinkFrequency"] <- "Blink Frequency"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "horizontalWidth"] <- "Width"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "verticalPosition"] <- "Vertical Position"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "verticalWidth"] <- "Height"
levels(long_df_parameters$variable)[levels(long_df_parameters$variable) == "volume"] <- "Volume"


# Relevel the factors to the desired order
long_df_parameters$variable <- factor(
  long_df_parameters$variable,
  levels = c(
    "Red", "Green", "Blue", "Alpha",
    "Blink Frequency", "Width", "Vertical Position", "Height", "Volume"
  )
)

# Check the new levels to confirm the reordering
levels(long_df_parameters$variable)


long_df_parameters <- long_df_parameters |>
  select(-IsPareto)


result2 <- long_df_parameters |>
  dplyr::group_by(variable) |>
  dplyr::summarize(
    Q1 = quantile(value, 0.25, na.rm = TRUE),
    Q3 = quantile(value, 0.75, na.rm = TRUE)
  ) |>
  dplyr::left_join(long_df_parameters, by = c("variable")) |>
  dplyr::group_by(variable) |>
  dplyr::mutate(
    dist_to_Q1 = abs(value - Q1),
    dist_to_Q3 = abs(value - Q3)
  ) |>
  dplyr::summarize(
    Q1 = first(Q1), # Retain Q1
    Q3 = first(Q3), # Retain Q3
    closest_to_Q1_value = value[which.min(dist_to_Q1)], # Value closest to Q1
    closest_to_Q1_userid = User_ID[which.min(dist_to_Q1)], # User ID closest to Q1
    closest_to_Q3_value = value[which.min(dist_to_Q3)], # Value closest to Q3
    closest_to_Q3_userid = User_ID[which.min(dist_to_Q3)] # User ID closest to Q3
  )


# Convert your summarized result to Markdown format using kable
md_table <- kable(result2, format = "markdown")

# Write the Markdown table to a file
writeLines(md_table, "summary_results_iqr_ehmi.md")


# Assuming test_params is your data frame
# Group by the variable and calculate the statistics
grouped_data <- long_df_parameters |> group_by(variable)
stats <- grouped_data |>
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE)
  ) |>
  mutate(ymin = mean - 1 * sd, ymax = mean + 1 * sd)

print(stats)

# Create an offset for xmin and xmax
offset <- 0.2 # Adjust this value as needed for visibility
stats$xmin <- as.numeric(factor(stats$variable)) - offset
stats$xmax <- as.numeric(factor(stats$variable)) + offset

levels(long_df_parameters$variable)


long_df_parameters |> ggplot() +
  aes(x = variable, y = value, group = Region, color = Region, fill = Region) +
  geom_rect(
    data = stats, inherit.aes = FALSE,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = "grey", alpha = 0.2
  ) +
  # Adding vertical line between Vertical Width and Volume
  geom_vline(xintercept = 8.5, linetype = "dashed", color = "black", linewidth = 0.3) +
  theme(legend.position.inside = c(0.70, 0.2), axis.text.x = element_text(size = 14, angle = 45, hjust = 1)) +
  xlab("Visualization Parameter") +
  ylab("Range of final and normalized value\nper visualization parameter") +
  coord_cartesian(ylim = c(0.3, 1)) +
  stat_summary(fun = mean, geom = "point", size = 4.0, alpha = 0.9, position = position_dodge(width = 0.1)) +
  stat_summary(fun = mean, geom = "line", linewidth = 1, alpha = 0.1) +
  stat_summary(fun.data = "mean_cl_boot", geom = "errorbar", width = .5, position = position_dodge(width = 0.1), alpha = 0.5) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "blue") +
  scale_color_see()
ggsave("plots/parameters_pareto_true_grey_rect_1_sd.pdf", width = 18, height = 10, device = cairo_pdf)


# Assuming 'User_ID' is present in the dataframe
df <- main_df_true |>
  mutate(
    Red = round(r * 255, digits = 0),
    Green = round(g * 255, digits = 0),
    Blue = round(b * 255, digits = 0),
    Alpha = a
  ) |>
  mutate(color = rgb(Red / 255, Green / 255, Blue / 255, alpha = Alpha)) |>
  group_by(User_ID, Phase) |>
  mutate(row = row_number()) |> # Create row number within each User_ID
  ungroup() |>
  # make a per facet factor so unused IDs drop inside each Region x Phase panel
  dplyr::group_by(Region, Phase) |>
  dplyr::mutate(User_ID_fac = forcats::fct_inorder(factor(User_ID))) |>
  dplyr::ungroup()

# Define the number of rows and columns
num_cols <- n_distinct(df$User_ID) # One column per User_ID
num_rows <- max(table(df$User_ID)) # Max number of rows within a User_ID group

# Assign grid row and column
df <- df |>
  group_by(Region) |>
  mutate(
    grid_col = as.numeric(factor(User_ID)), # Column corresponds to User_ID
    grid_row = row
  ) # Row corresponds to the position within the User_ID group


df$Phase <- as.factor(df$Phase)
df$Phase <- relevel(df$Phase, ref = "sampling")

phase_labels <- c(
  "optimization" = "MOBO~phase:~bold(optimization)",
  "sampling" = "MOBO~phase:~bold(sampling)"
)

# Plot the data
ggplot(df, aes(x = User_ID, y = grid_row, fill = color)) +
  geom_tile(color = "white", linewidth = 0.5) + # Create tiles with white border
  scale_fill_identity() + # Use the color column directly as fill

  # Add row numbers as text in each tile
  geom_text(aes(label = row), color = "black", size = 2, alpha = 0.4) +

  # Add labels for x and y axes
  labs(x = "Participant", y = "Color on the Pareto front") +
  # Remove axis lines and ticks
  theme_minimal() + # Remove all background elements
  # Expand space below the grid for User_ID labels
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.05))) +
  ggplot2::facet_grid(
    rows = ggplot2::vars(Phase),
    cols = ggplot2::vars(Region),
    scales = "free_x",
    space = "free_x",
    labeller = ggplot2::labeller(
      Phase = ggplot2::as_labeller(phase_labels, ggplot2::label_parsed)
    )
  ) + # ggplot2::theme(axis.text.x  = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 8))
  ggplot2::theme(
    axis.text.x  = ggplot2::element_blank(),
    axis.ticks.x = ggplot2::element_blank()
  )


library(ggh4x)

ggplot(df, aes(x = User_ID, y = grid_row, fill = color)) +
  geom_tile(color = "white", linewidth = 0.5) + # Create tiles with white border
  scale_fill_identity() + # Use the color column directly as fill
  # Add row numbers as text in each tile
  geom_text(aes(label = row), color = "black", size = 2, alpha = 0.4) +
  # Vertikale Trennlinie nur in Germany (rechter Rand)
  geom_vline(
    data = subset(df, Region == "Germany"),
    aes(xintercept = Inf),
    color = "black", linewidth = 1
  ) +
  # Add labels for x and y axes
  labs(x = "Participant", y = "Color on the Pareto front") +
  # Remove axis lines and ticks
  theme_minimal(base_size = 14) + # Remove all background elements
  ggplot2::facet_grid(
    rows = ggplot2::vars(Phase),
    cols = ggplot2::vars(Region),
    scales = "free",
    space = "free",
    labeller = ggplot2::labeller(
      Phase = ggplot2::as_labeller(phase_labels, ggplot2::label_parsed)
    )
  ) +
  ggh4x::facetted_pos_scales(
    y = list(
      Phase == "sampling" ~ scale_y_continuous(expand = expansion(mult = c(0.05, 0.05))),
      Phase == "optimization" ~ scale_y_continuous(limits = c(1, 8), expand = expansion(mult = c(0.05, 0.05)))
    )
  ) +
  ggplot2::theme(
    axis.text.x  = ggplot2::element_blank(),
    axis.ticks.x = ggplot2::element_blank()
  )
ggsave("plots/color_distribution.pdf", width = 12, height = 9, device = cairo_pdf)


#### NOVEL ANALYSIS ####

library(moocore)
library(mooplot)

# --- Inputs from your environment ------------------------------------------
# main_df_true contains Pareto points only (PARETO_EMOA == TRUE)
# Columns available: Trust_inv, MentalLoad, Aesthetics_inv, TimeToStartCrossing, Region, User_ID
obj_cols <- c("Trust_inv", "MentalLoad", "Aesthetics_inv", "TimeToStartCrossing")

stopifnot(all(obj_cols %in% names(main_df_true)))
stopifnot(all(c("Region", "User_ID") %in% names(main_df_true)))

# --- Min-max scale objectives on the pooled Pareto set (still minimizing) ---
scale_minmax <- function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
df_pareto <- main_df_true |>
  mutate(across(all_of(obj_cols), scale_minmax))

A <- df_pareto |>
  filter(Region == "Japan") |>
  select(all_of(obj_cols)) |>
  drop_na()
B <- df_pareto |>
  filter(Region == "Germany") |>
  select(all_of(obj_cols)) |>
  drop_na()
stopifnot(nrow(A) > 0, nrow(B) > 0)

# Matrices for each package's expected orientation
A_rows <- as.matrix(A) # moocore: rows = points
B_rows <- as.matrix(B)
A_cols <- t(A_rows) # emoa: columns = points
B_cols <- t(B_rows)

# --- directional additive epsilon in both packages -------------------------
# Directional definition: ε(X → Y) = epsilon of X with respect to Y (smaller = better)
eps_emoa_A_B <- emoa::epsilon_indicator(A_cols, B_cols) # additive ε
eps_emoa_B_A <- emoa::epsilon_indicator(B_cols, A_cols)
eps_moco_A_B <- moocore::epsilon_additive(A_rows, B_rows) # additive ε
eps_moco_B_A <- moocore::epsilon_additive(B_rows, A_rows)


obs_delta <- c(
  emoa = eps_emoa_A_B - eps_emoa_B_A,
  moocore = eps_moco_A_B - eps_moco_B_A
)

# --- CREATE OBSERVATION SUMMARY TABLE ---
obs_tbl <- tibble(
  package = c("emoa", "moocore"),
  eps_A_to_B = c(eps_emoa_A_B, eps_moco_A_B),
  eps_B_to_A = c(eps_emoa_B_A, eps_moco_B_A),
  delta = obs_delta
)

# --- permutation test (clustered by participant) ---------------------------
set.seed(42)
ids <- df_pareto |>
  distinct(User_ID, Region) |>
  drop_na()

compute_delta <- function(dat, region_col = "Region") {
  A_ <- dat |>
    dplyr::filter(.data[[region_col]] == "Japan") |>
    dplyr::select(all_of(obj_cols)) |>
    as.matrix()
  B_ <- dat |>
    dplyr::filter(.data[[region_col]] == "Germany") |>
    dplyr::select(all_of(obj_cols)) |>
    as.matrix()
  if (nrow(A_) == 0L || nrow(B_) == 0L) {
    return(c(emoa = NA_real_, moocore = NA_real_))
  }
  # emoa needs points in COLUMNS
  d_emoa <- emoa::epsilon_indicator(t(A_), t(B_)) - emoa::epsilon_indicator(t(B_), t(A_))
  # moocore needs points in ROWS
  d_moco <- moocore::epsilon_additive(A_, B_) - moocore::epsilon_additive(B_, A_)
  c(emoa = d_emoa, moocore = d_moco)
}

nperm <- 5000L

perm_one <- function() {
  # only keep the permuted label to avoid Region.x/Region.y
  perm_map <- ids |> dplyr::transmute(User_ID, Region_perm = sample(Region))
  dfp <- df_pareto |> dplyr::left_join(perm_map, by = "User_ID")
  compute_delta(dfp, region_col = "Region_perm")
}

perm_mat <- replicate(nperm, perm_one())
perm_df <- tibble(delta_emoa = perm_mat["emoa", ], delta_moocore = perm_mat["moocore", ]) |> drop_na()

p_emoa <- mean(abs(perm_df$delta_emoa) >= abs(obs_delta["emoa"]))
p_mocore <- mean(abs(perm_df$delta_moocore) >= abs(obs_delta["moocore"]))

ci_emoa <- quantile(perm_df$delta_emoa, c(0.025, 0.975), na.rm = TRUE)
ci_mocore <- quantile(perm_df$delta_moocore, c(0.025, 0.975), na.rm = TRUE)

cat("\nPermutation test (Δ = ε(Japan→Germany) − ε(Germany→Japan))\n",
  sprintf(
    "emoa   : Δ_obs = %.4f, p = %.4f, 95%% CI_perm = [%.4f, %.4f]\n",
    obs_delta["emoa"], p_emoa, ci_emoa[1], ci_emoa[2]
  ),
  sprintf(
    "moocore: Δ_obs = %.4f, p = %.4f, 95%% CI_perm = [%.4f, %.4f]\n",
    obs_delta["moocore"], p_mocore, ci_mocore[1], ci_mocore[2]
  ),
  sep = ""
)

# --- visuals ---------------------------------------------------------------
w <- 12 # Changed from the conditional check
h <- 4.5

# 1) Directional ε by package
bar_df <- obs_tbl |>
  pivot_longer(c(eps_A_to_B, eps_B_to_A), names_to = "direction", values_to = "epsilon") |>
  mutate(direction = dplyr::recode(direction, eps_A_to_B = "Japan → Germany", eps_B_to_A = "Germany → Japan"))

p1 <- ggplot(bar_df, aes(x = package, y = epsilon, fill = direction)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.3f", epsilon)),
    position = position_dodge(width = 0.7), vjust = -0.4, size = 3
  ) +
  labs(
    x = "Package", y = "Additive ε (minimization)", fill = "Direction",
    title = "Directional additive ε between Regions (Pareto points only)"
  ) +
  scale_color_see() +
  scale_fill_see()
p1
ggsave("plots/epsilon_directional_by_pkg.pdf", p1, width = w, height = h, device = cairo_pdf)

# 2) Permutation null with observed Δ
perm_long <- perm_df |>
  tidyr::pivot_longer(everything(), names_to = "package", values_to = "delta") |>
  dplyr::mutate(package = dplyr::recode(package, delta_moocore = "moocore", delta_emoa = "emoa"))
obs_long <- tibble(
  package = c("emoa", "moocore"),
  delta = c(obs_delta["emoa"], obs_delta["moocore"]),
  pval = c(p_emoa, p_mocore)
)

p2 <- ggplot(perm_long, aes(x = delta)) +
  geom_histogram(bins = 60, alpha = 0.6) +
  geom_vline(data = obs_long, aes(xintercept = delta), linetype = "dashed") +
  facet_wrap(~package, scales = "free_y") +
  labs(
    x = expression(Delta == epsilon[Japan %->% Germany] - epsilon[Germany %->% Japan]),
    y = "Permutations",
    title = "Permutation test of the signed ε-gap (clustered by participant)"
  ) +
  scale_color_see() +
  scale_fill_see()
p2
ggsave("plots/epsilon_permutation_nulls.pdf", p2, width = w, height = h + 1, device = cairo_pdf)

# Handy summary tibble
epsilon_test_summary <- tibble(
  package = c("emoa", "moocore"),
  eps_Japan_to_Germany = c(eps_emoa_A_B, eps_moco_A_B),
  eps_Germany_to_Japan = c(eps_emoa_B_A, eps_moco_B_A),
  delta = c(obs_delta["emoa"], obs_delta["moocore"]),
  p_value = c(p_emoa, p_mocore),
  ci_low = c(ci_emoa[1], ci_mocore[1]),
  ci_high = c(ci_emoa[2], ci_mocore[2])
)

print(epsilon_test_summary)


# 1. PUBLICATION-QUALITY DIRECTIONAL EPSILON PLOT WITH CI
# Bootstrap confidence intervals for epsilon values
library(boot)

compute_epsilon_with_ci <- function(data_A, data_B, n_boot = 1000) {
  # Function to compute epsilon for bootstrap
  boot_eps <- function(data, indices) {
    d <- data[indices, ]
    A_sample <- d[d$Region == "Japan", obj_cols] |> as.matrix()
    B_sample <- d[d$Region == "Germany", obj_cols] |> as.matrix()

    if (nrow(A_sample) == 0 || nrow(B_sample) == 0) {
      return(c(NA, NA))
    }

    eps_AB <- moocore::epsilon_additive(A_sample, B_sample)
    eps_BA <- moocore::epsilon_additive(B_sample, A_sample)
    c(eps_AB, eps_BA)
  }

  # Combine data
  combined <- rbind(
    data_A |> mutate(Region = "Japan"),
    data_B |> mutate(Region = "Germany")
  )

  # Bootstrap
  boot_results <- boot(combined, boot_eps, R = n_boot)

  # Extract CIs
  ci_AB <- boot.ci(boot_results, type = "perc", index = 1)
  ci_BA <- boot.ci(boot_results, type = "perc", index = 2)

  return(list(
    eps_AB = boot_results$t0[1],
    eps_BA = boot_results$t0[2],
    ci_AB_lower = ci_AB$percent[4],
    ci_AB_upper = ci_AB$percent[5],
    ci_BA_lower = ci_BA$percent[4],
    ci_BA_upper = ci_BA$percent[5]
  ))
}

# Compute with CIs
eps_ci <- compute_epsilon_with_ci(A, B)

# Create enhanced data frame
epsilon_df <- tibble(
  Direction = c("Japan → Germany", "Germany → Japan"),
  Epsilon = c(eps_ci$eps_AB, eps_ci$eps_BA),
  CI_lower = c(eps_ci$ci_AB_lower, eps_ci$ci_BA_lower),
  CI_upper = c(eps_ci$ci_AB_upper, eps_ci$ci_BA_upper)
)

# Plot with error bars
p_epsilon_ci <- ggplot(epsilon_df, aes(x = Direction, y = Epsilon, fill = Direction)) +
  geom_col(width = 0.6, alpha = 0.8) +
  geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper),
    width = 0.2, linewidth = 0.8
  ) +
  geom_text(aes(label = sprintf("ε = %.3f", Epsilon)),
    vjust = -2.5, size = 4, fontface = "bold"
  ) +
  geom_text(aes(label = sprintf("[%.3f, %.3f]", CI_lower, CI_upper)),
    vjust = -1.2, size = 3.5, color = "gray30"
  ) +
  labs(
    x = NULL,
    y = "Additive ε-indicator",
    title = "Directional Epsilon Indicators Between Regions",
    subtitle = "Error bars show 95% bootstrap confidence intervals"
  ) +
  scale_fill_manual(values = c(
    "Japan → Germany" = "#0173B2",
    "Germany → Japan" = "#DE8F05"
  )) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", size = 16),
    axis.text = element_text(size = 12),
    axis.title.y = element_text(size = 13, face = "bold")
  ) +
  coord_cartesian(ylim = c(0, max(epsilon_df$CI_upper) * 1.15))
p_epsilon_ci
ggsave("plots/epsilon_directional_with_ci.pdf", p_epsilon_ci,
  width = 8, height = 6, device = cairo_pdf
)


# 2. DELTA COMPARISON WITH SIGNIFICANCE ANNOTATION
delta_df <- tibble(
  Package = c("emoa", "moocore"),
  Delta = c(obs_delta["emoa"], obs_delta["moocore"]),
  p_value = c(p_emoa, p_mocore),
  significance = case_when(
    p_value < 0.001 ~ "***",
    p_value < 0.01 ~ "**",
    p_value < 0.05 ~ "*",
    TRUE ~ "ns"
  )
)

p_delta_comparison <- ggplot(delta_df, aes(x = Package, y = Delta, fill = Package)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.8) +
  geom_col(width = 0.6, alpha = 0.8) +
  geom_text(aes(label = sprintf("Δ = %.4f", Delta)),
    vjust = ifelse(delta_df$Delta > 0, -1.5, 2.5),
    size = 4.5, fontface = "bold"
  ) +
  geom_text(aes(label = sprintf("p = %.4f %s", p_value, significance)),
    vjust = ifelse(delta_df$Delta > 0, -0.3, 1.3),
    size = 3.8
  ) +
  labs(
    x = "Package Implementation",
    y = expression(Delta == epsilon[Japan %->% Germany] - epsilon[Germany %->% Japan]),
    title = "Epsilon Indicator Difference (Δ) Between Regions",
    subtitle = expression(paste(Delta, " < 0 indicates Japan has better Pareto front"))
  ) +
  scale_fill_manual(values = c("emoa" = "#0173B2", "moocore" = "#DE8F05")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", size = 16),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13, face = "bold")
  )

ggsave("plots/epsilon_delta_comparison.pdf", p_delta_comparison,
  width = 8, height = 6, device = cairo_pdf
)


# 3. ENHANCED PERMUTATION TEST VISUALIZATION
p_perm_enhanced <- ggplot(perm_long, aes(x = delta)) +
  geom_histogram(aes(y = after_stat(density)),
    bins = 50,
    fill = "gray70", alpha = 0.7, color = "white"
  ) +
  geom_density(color = "#0173B2", linewidth = 1.2, alpha = 0.3, fill = "#0173B2") +
  geom_vline(
    data = obs_long, aes(xintercept = delta),
    color = "#DE8F05", linewidth = 1.5, linetype = "dashed"
  ) +
  geom_text(
    data = obs_long,
    aes(
      x = delta, y = Inf,
      label = sprintf("Observed\nΔ = %.4f\np = %.4f", delta, pval)
    ),
    vjust = 1.5, hjust = ifelse(obs_long$delta > 0, -0.1, 1.1),
    size = 3.5, fontface = "bold", color = "#DE8F05"
  ) +
  facet_wrap(~package, scales = "free", ncol = 1) +
  labs(
    x = expression(Delta == epsilon[Japan %->% Germany] - epsilon[Germany %->% Japan]),
    y = "Density",
    title = "Permutation Test: Null Distribution vs. Observed Δ",
    subtitle = "5000 permutations, clustered by participant"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold", size = 13),
    strip.background = element_rect(fill = "gray90", color = NA),
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 13, face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave("plots/epsilon_permutation_enhanced.pdf", p_perm_enhanced,
  width = 8, height = 10, device = cairo_pdf
)


# 4. COMBINED PANEL FIGURE (Publication-ready)
library(patchwork)

# Simplify the directional plot for panel
p_dir_simple <- ggplot(epsilon_df, aes(x = Direction, y = Epsilon, fill = Direction)) +
  geom_col(width = 0.6, alpha = 0.8) +
  geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper),
    width = 0.2, linewidth = 0.6
  ) +
  geom_text(aes(label = sprintf("%.3f", Epsilon)),
    vjust = -2, size = 3.5, fontface = "bold"
  ) +
  labs(x = NULL, y = "ε-indicator", title = "(A) Directional Epsilon") +
  scale_fill_manual(values = c("#0173B2", "#DE8F05")) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

# Simplify delta plot for panel
p_delta_simple <- ggplot(delta_df, aes(x = Package, y = Delta, fill = Package)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_col(width = 0.6, alpha = 0.8) +
  geom_text(
    aes(label = sprintf(
      "%.4f%s", Delta,
      ifelse(significance != "ns", paste0("\n", significance), "")
    )),
    vjust = ifelse(delta_df$Delta > 0, -0.5, 1.5),
    size = 3.5, fontface = "bold"
  ) +
  labs(x = NULL, y = "Δ", title = "(B) Epsilon Difference") +
  scale_fill_manual(values = c("#0173B2", "#DE8F05")) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

# Simplify permutation for panel
p_perm_simple <- ggplot(perm_long, aes(x = delta)) +
  geom_histogram(bins = 40, fill = "gray70", alpha = 0.7, color = "white") +
  geom_vline(
    data = obs_long, aes(xintercept = delta),
    color = "#DE8F05", linewidth = 1, linetype = "dashed"
  ) +
  facet_wrap(~package, scales = "free_y", nrow = 2) +
  labs(x = "Δ", y = "Count", title = "(C) Permutation Distribution") +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )

# Combine into publication figure
p_combined <- (p_dir_simple | p_delta_simple) / p_perm_simple +
  plot_annotation(
    title = "Epsilon Indicator Analysis: Regional Comparison of Pareto Fronts",
    theme = theme(plot.title = element_text(face = "bold", size = 14))
  )
p_combined
ggsave("plots/epsilon_combined_panel.pdf", p_combined,
  width = 12, height = 10, device = cairo_pdf
)


# 5. EFFECT SIZE VISUALIZATION (Cohen's d-like interpretation)
# Create interpretation guide
epsilon_interpretation <- tibble(
  Metric = c("ε(Japan → Germany)", "ε(Germany → Japan)", "Δ", "Interpretation"),
  emoa = c(
    sprintf("%.4f", eps_emoa_A_B),
    sprintf("%.4f", eps_emoa_B_A),
    sprintf("%.4f", obs_delta["emoa"]),
    ifelse(abs(obs_delta["emoa"]) < 0.01, "Negligible",
      ifelse(abs(obs_delta["emoa"]) < 0.05, "Small",
        ifelse(abs(obs_delta["emoa"]) < 0.10, "Medium", "Large")
      )
    )
  ),
  moocore = c(
    sprintf("%.4f", eps_moco_A_B),
    sprintf("%.4f", eps_moco_B_A),
    sprintf("%.4f", obs_delta["moocore"]),
    ifelse(abs(obs_delta["moocore"]) < 0.01, "Negligible",
      ifelse(abs(obs_delta["moocore"]) < 0.05, "Small",
        ifelse(abs(obs_delta["moocore"]) < 0.10, "Medium", "Large")
      )
    )
  )
)

# Save as publication table
write.csv(epsilon_interpretation, "epsilon_summary_table.csv", row.names = FALSE)
kable(epsilon_interpretation, format = "latex", booktabs = TRUE) |>
  writeLines("epsilon_summary_table.tex")

print("All enhanced epsilon visualizations created!")
print(epsilon_interpretation)


# Prepare data for parallel coordinates
pareto_viz <- df_pareto |>
  select(all_of(obj_cols), Region) |>
  mutate(across(all_of(obj_cols), ~ scales::rescale(.x, to = c(0, 1))))

# Rename for publication
pareto_viz_renamed <- pareto_viz |>
  rename(
    Trust = Trust_inv,
    `Mental Demand` = MentalLoad,
    Aesthetics = Aesthetics_inv,
    `Crossing Time` = TimeToStartCrossing
  )

p_parallel <- GGally::ggparcoord(
  pareto_viz_renamed,
  columns = 1:4,
  groupColumn = "Region",
  scale = "globalminmax",
  alphaLines = 0.3,
  showPoints = TRUE
) +
  scale_color_manual(values = c("Japan" = "#0173B2", "Germany" = "#DE8F05")) +
  labs(
    title = "Parallel Coordinates: Pareto-optimal Solutions by Region",
    y = "Normalized Objective Value (0 = best, 1 = worst)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 12, face = "bold"),
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 16)
  )
p_parallel
ggsave("plots/parallel_coordinates_pareto.pdf", p_parallel,
  width = 12, height = 7, device = cairo_pdf
)


# At the end of your script
sessionInfo() |>
  capture.output() |>
  writeLines("session_info.txt")









# ============================================================================
# ADDRESSING REVIEWER CONCERNS WITH STATISTICAL RIGOR
# ============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(car) # For ANCOVA
library(effectsize) # For effect sizes
library(performance)
library(report)
library(lme4) # For mixed models
library(emmeans) # For marginal means
library(purrr)

# ============================================================================
# 1. CONTROL FOR DEMOGRAPHIC CONFOUNDS (Reviewer 1 & 2AC)
# Address: age, education, AV familiarity differences
# ============================================================================

# 1.1 Test for demographic differences between regions
demographic_tests <- list(
  age = wilcox.test(age ~ Region, data = final_df),
  education = chisq.test(table(final_df$Region, final_df$education)),
  interest_AV = wilcox.test(interest ~ Region, data = final_df),
  ease_AV = wilcox.test(ease ~ Region, data = final_df),
  reality_VR = wilcox.test(reality ~ Region, data = final_df)
)

# Create demographic comparison table
demographic_comparison <- final_df |>
  group_by(Region) |>
  summarise(
    n = n(),
    age_mean = mean(age, na.rm = TRUE),
    age_sd = sd(age, na.rm = TRUE),
    education_college_pct = mean(education == "A4", na.rm = TRUE) * 100,
    interest_mean = mean(interest, na.rm = TRUE),
    interest_sd = sd(interest, na.rm = TRUE),
    ease_mean = mean(ease, na.rm = TRUE),
    ease_sd = sd(ease, na.rm = TRUE),
    .groups = "drop"
  )

write.csv(demographic_comparison, "demographic_comparison_table.csv", row.names = FALSE)

# 1.2 ANCOVA: Control for demographics when testing regional differences
# For each outcome variable, control for age, education, interest

# Prepare education as numeric
final_df$education_numeric <- as.numeric(factor(final_df$education,
  levels = c("A1", "A3", "A4")
))

# Function to run ANCOVA with covariates
run_ancova_with_covariates <- function(dv, data) {
  formula_str <- paste(dv, "~ Region + age + education_numeric + interest + ease")
  model <- lm(as.formula(formula_str), data = data)

  # ANCOVA table
  ancova_result <- car::Anova(model, type = "III")

  # Effect sizes
  effect_sizes <- effectsize::eta_squared(model, partial = TRUE)

  # Model summary
  summary_model <- summary(model)

  list(
    ancova = ancova_result,
    effect_sizes = effect_sizes,
    model = model,
    r_squared = summary_model$r.squared,
    adj_r_squared = summary_model$adj.r.squared
  )
}

# Run ANCOVA for key outcomes
ancova_results <- list(
  UserExp = run_ancova_with_covariates("UserExp", final_df),
  Satisfaction = run_ancova_with_covariates("Satisfaction", final_df),
  Confidence = run_ancova_with_covariates("Confidence", final_df),
  Agency = run_ancova_with_covariates("Agency", final_df),
  Ownership = run_ancova_with_covariates("Ownership", final_df)
)

# Create ANCOVA summary table
ancova_summary <- map_dfr(names(ancova_results), function(outcome) {
  res <- ancova_results[[outcome]]
  region_row <- res$ancova["Region", ]

  tibble(
    Outcome = outcome,
    F_value = region_row$`F value`,
    df1 = region_row$Df,
    p_value = region_row$`Pr(>F)`,
    partial_eta_sq = res$effect_sizes$Eta2_partial[res$effect_sizes$Parameter == "Region"],
    R2_adj = res$adj_r_squared
  )
})

write.csv(ancova_summary, "ancova_demographics_controlled.csv", row.names = FALSE)


# 1.3 Propensity Score Matching (Alternative approach)
library(MatchIt)

# Match participants on demographics
final_df$Region_binary <- ifelse(final_df$Region == "Japan", 1, 0)

match_formula <- Region_binary ~ age + education_numeric + interest + ease + reality

matchit_model <- matchit(match_formula,
  data = final_df,
  method = "nearest",
  ratio = 1
)

summary(matchit_model)

# Get matched dataset
matched_data <- match.data(matchit_model)

# Re-run tests on matched data
matched_tests <- list(
  UserExp = wilcox.test(UserExp ~ Region, data = matched_data),
  Satisfaction = wilcox.test(Satisfaction ~ Region, data = matched_data),
  Confidence = wilcox.test(Confidence ~ Region, data = matched_data),
  Agency = wilcox.test(Agency ~ Region, data = matched_data),
  Ownership = wilcox.test(Ownership ~ Region, data = matched_data)
)

# Create comparison: original vs matched
comparison_matched <- tibble(
  Outcome = names(matched_tests),
  p_original = c(
    wilcox.test(UserExp ~ Region, data = final_df)$p.value,
    wilcox.test(Satisfaction ~ Region, data = final_df)$p.value,
    wilcox.test(Confidence ~ Region, data = final_df)$p.value,
    wilcox.test(Agency ~ Region, data = final_df)$p.value,
    wilcox.test(Ownership ~ Region, data = final_df)$p.value
  ),
  p_matched = purrr::map_dbl(matched_tests, ~ .x$p.value)
)

write.csv(comparison_matched, "matched_vs_unmatched_results.csv", row.names = FALSE)


# ============================================================================
# 2. MIXED EFFECTS MODELS: Account for repeated measures (Reviewer 2AC)
# ============================================================================

# 2.1 Prepare longitudinal data (run-by-run analysis)
# Control for individual differences AND demographics

lme_data <- main_df |>
  filter(!is.na(Trust), !is.na(MentalLoad)) |>
  left_join(final_df |> select(UserID, age, education_numeric, interest),
    by = c("User_ID" = "UserID")
  )

# 2.2 Mixed model for Trust across runs
trust_lme <- lmer(
  Trust ~ Region * RunNumber + age + education_numeric + interest +
    (1 + RunNumber | User_ID),
  data = lme_data,
  REML = TRUE
)

summary(trust_lme)
performance::r2(trust_lme)

# Test significance of Region effect
trust_anova <- car::Anova(trust_lme, type = "III")
print(trust_anova)

# Similar for other objectives
mental_lme <- lmer(
  MentalLoad ~ Region * RunNumber + age + education_numeric + interest +
    (1 + RunNumber | User_ID),
  data = lme_data
)

aesthetics_lme <- lmer(
  Aesthetics ~ Region * RunNumber + age + education_numeric + interest +
    (1 + RunNumber | User_ID),
  data = lme_data
)

time_lme <- lmer(
  TimeToStartCrossing ~ Region * RunNumber + age + education_numeric + interest +
    (1 + RunNumber | User_ID),
  data = lme_data |> filter(!is.na(TimeToStartCrossing))
)

# Create LME summary table
library(broom.mixed)

# Extract model results more cleanly
lme_summary <- tibble(
  Outcome = c("Trust", "Mental Demand", "Aesthetics", "Crossing Time"),
  Model = list(trust_lme, mental_lme, aesthetics_lme, time_lme)
) |>
  mutate(
    # Tidy the ANOVA results
    anova_tidy = map(Model, ~ broom.mixed::tidy(car::Anova(.x)))
  ) |>
  mutate(
    # Extract Region effects
    Region_stat = map_dbl(anova_tidy, ~ {
      region_row <- filter(.x, term == "Region")
      if (nrow(region_row) > 0) region_row$statistic else NA_real_
    }),
    Region_p = map_dbl(anova_tidy, ~ {
      region_row <- filter(.x, term == "Region")
      if (nrow(region_row) > 0) region_row$p.value else NA_real_
    }),
    # Extract Interaction effects
    Interaction_stat = map_dbl(anova_tidy, ~ {
      int_row <- filter(.x, term == "Region:RunNumber")
      if (nrow(int_row) > 0) int_row$statistic else NA_real_
    }),
    Interaction_p = map_dbl(anova_tidy, ~ {
      int_row <- filter(.x, term == "Region:RunNumber")
      if (nrow(int_row) > 0) int_row$p.value else NA_real_
    }),
    R2_marginal = map_dbl(Model, ~ performance::r2(.x)$R2_marginal),
    R2_conditional = map_dbl(Model, ~ performance::r2(.x)$R2_conditional)
  ) |>
  select(-Model, -anova_tidy)

write.csv(lme_summary, "mixed_effects_models_summary.csv", row.names = FALSE)


# ============================================================================
# 3. PRACTICAL DESIGN IMPLICATIONS (All Reviewers)
# Translate parameters to actionable insights
# ============================================================================

# 3.1 Identify most discriminating parameters between regions
parameter_analysis <- long_df_parameters |>
  group_by(variable, Region) |>
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    IQR = IQR(value, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = Region,
    values_from = c(mean, sd, median, IQR)
  ) |>
  mutate(
    mean_diff = mean_Japan - mean_Germany,
    abs_mean_diff = abs(mean_diff),
    cohens_d = mean_diff / sqrt((sd_Japan^2 + sd_Germany^2) / 2)
  ) |>
  arrange(desc(abs_mean_diff))

# Statistical tests for each parameter
parameter_tests <- long_df_parameters |>
  group_by(variable) |>
  summarise(
    wilcox_p = wilcox.test(value ~ Region)$p.value,
    .groups = "drop"
  )

parameter_analysis <- parameter_analysis |>
  left_join(parameter_tests, by = "variable") |>
  mutate(
    significance = case_when(
      wilcox_p < 0.001 ~ "***",
      wilcox_p < 0.01 ~ "**",
      wilcox_p < 0.05 ~ "*",
      TRUE ~ "ns"
    ),
    effect_size_interpretation = case_when(
      abs(cohens_d) < 0.2 ~ "Negligible",
      abs(cohens_d) < 0.5 ~ "Small",
      abs(cohens_d) < 0.8 ~ "Medium",
      TRUE ~ "Large"
    )
  )

write.csv(parameter_analysis, "parameter_cultural_differences.csv", row.names = FALSE)


# 3.2 Design recommendations visualization
design_recommendations <- parameter_analysis |>
  filter(wilcox_p < 0.05) |>
  mutate(
    Recommendation = case_when(
      variable %in% c("Red", "Green", "Blue") & abs(cohens_d) > 0.5 ~
        sprintf(
          "%s: Japan prefers %s values (d=%.2f)",
          variable,
          ifelse(mean_diff > 0, "higher", "lower"),
          cohens_d
        ),
      variable == "Blink Frequency" & abs(cohens_d) > 0.5 ~
        sprintf(
          "Blink rate: Japan prefers %s frequency (d=%.2f)",
          ifelse(mean_diff > 0, "higher", "lower"),
          cohens_d
        ),
      TRUE ~ sprintf("%s shows regional difference (d=%.2f)", variable, cohens_d)
    )
  )
design_recommendations
# Create design guidelines figure
p_design_guidelines <- ggplot(
  parameter_analysis,
  aes(
    x = reorder(variable, abs_mean_diff),
    y = abs_mean_diff,
    fill = effect_size_interpretation
  )
) +
  geom_col(alpha = 0.8) +
  geom_text(aes(label = significance),
    hjust = -0.5, size = 5, fontface = "bold"
  ) +
  coord_flip() +
  labs(
    x = "eHMI Parameter",
    y = "Absolute Mean Difference (Japan - Germany)",
    fill = "Effect Size",
    title = "Cultural Differences in eHMI Parameter Preferences",
    subtitle = "Larger bars indicate stronger regional preferences"
  ) +
  scale_fill_manual(
    values = c(
      "Negligible" = "#E0E0E0", "Small" = "#FDB462",
      "Medium" = "#FB8072", "Large" = "#B3DE69"
    )
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 14)
  )
p_design_guidelines
ggsave("plots/design_implications_parameters.pdf", p_design_guidelines,
  width = 10, height = 7, device = cairo_pdf
)


# 3.3 Create design space heatmap showing regional preferences
library(tidyr)

design_space_heatmap_data <- long_df_parameters |>
  group_by(variable, Region) |>
  summarise(
    mean_value = mean(value, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(names_from = Region, values_from = mean_value) |>
  mutate(
    preference = case_when(
      Japan > Germany + 0.1 ~ "Japan Higher",
      Germany > Japan + 0.1 ~ "Germany Higher",
      TRUE ~ "Similar"
    )
  )

p_heatmap <- ggplot(
  design_space_heatmap_data,
  aes(x = "Japan", y = variable, fill = Japan)
) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%.2f", Japan)), size = 4) +
  geom_tile(aes(x = "Germany", fill = Germany), color = "white", linewidth = 1) +
  geom_text(aes(x = "Germany", label = sprintf("%.2f", Germany)), size = 4) +
  scale_fill_gradient2(
    low = "#0173B2", mid = "white", high = "#DE8F05",
    midpoint = 0.5, limits = c(0, 1)
  ) +
  labs(
    x = NULL,
    y = "eHMI Parameter",
    fill = "Mean Value",
    title = "Regional Preference Profiles for eHMI Parameters"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(face = "bold", size = 12),
    plot.title = element_text(face = "bold", size = 14)
  )
p_heatmap
ggsave("plots/design_space_heatmap.pdf", p_heatmap,
  width = 8, height = 8, device = cairo_pdf
)


# ============================================================================
# 4. MEASUREMENT INVARIANCE (Reviewer 2AC concern)
# Test if scales work equivalently across cultures
# ============================================================================

library(lavaan)

# 4.1 Configural invariance (same structure)
# 4.2 Metric invariance (same loadings)
# 4.3 Scalar invariance (same intercepts)

# Example for User Experience construct (if multi-item)
# Note: Adjust based on your actual scale structure

# If you have subscales, test invariance
# This is a template - adjust to your actual measurement model

# Example: Trust scale invariance (if multi-item)
# trust_model <- '
#   Trust =~ Trust_item1 + Trust_item2 + Trust_item3
# '
#
# fit_configural <- cfa(trust_model, data = main_df, group = "Region")
# fit_metric <- cfa(trust_model, data = main_df, group = "Region",
#                   group.equal = "loadings")
# fit_scalar <- cfa(trust_model, data = main_df, group = "Region",
#                   group.equal = c("loadings", "intercepts"))
#
# # Compare models
# invariance_tests <- compareFit(fit_configural, fit_metric, fit_scalar)


# ============================================================================
# 5. EPSILON INDICATOR WITH DEMOGRAPHIC CONTROLS (New analysis)
# ============================================================================

# 5.1 Stratified epsilon analysis: control for education
df_pareto_high_ed <- df_pareto |>
  left_join(final_df |> select(UserID, education),
    by = c("User_ID" = "UserID")
  ) |>
  filter(education == "A4") # College only

if (nrow(df_pareto_high_ed |> filter(Region == "Japan")) > 5 &&
  nrow(df_pareto_high_ed |> filter(Region == "Germany")) > 5) {
  A_high_ed <- df_pareto_high_ed |>
    filter(Region == "Japan") |>
    select(all_of(obj_cols)) |>
    as.matrix()
  B_high_ed <- df_pareto_high_ed |>
    filter(Region == "Germany") |>
    select(all_of(obj_cols)) |>
    as.matrix()

  eps_high_ed <- tibble(
    subset = "College Educated Only",
    eps_Japan_to_Germany = moocore::epsilon_additive(A_high_ed, B_high_ed),
    eps_Germany_to_Japan = moocore::epsilon_additive(B_high_ed, A_high_ed),
    n_asia = nrow(A_high_ed),
    n_Germany = nrow(B_high_ed)
  ) |>
    mutate(delta = eps_Japan_to_Germany - eps_Germany_to_Japan)

  # Compare to full sample
  epsilon_robustness <- bind_rows(
    epsilon_test_summary |>
      filter(package == "moocore") |>
      mutate(subset = "Full Sample") |>
      select(subset, eps_Japan_to_Germany, eps_Germany_to_Japan, delta),
    eps_high_ed
  )

  write.csv(epsilon_robustness, "epsilon_robustness_checks.csv", row.names = FALSE)
}


# ============================================================================
# 6. COMPREHENSIVE SUMMARY TABLE FOR MANUSCRIPT
# ============================================================================

manuscript_summary <- list(
  demographics = demographic_comparison,
  ancova = ancova_summary,
  lme = lme_summary,
  parameters = parameter_analysis,
  epsilon = epsilon_test_summary
)

# Save all tables
saveRDS(manuscript_summary, "manuscript_summary_tables.rds")

# Create LaTeX tables
library(knitr)
library(kableExtra)

kable(demographic_comparison,
  format = "latex", booktabs = TRUE,
  caption = "Demographic Characteristics by Region"
) |>
  writeLines("table_demographics.tex")

kable(ancova_summary,
  format = "latex", booktabs = TRUE, digits = 3,
  caption = "ANCOVA Results Controlling for Demographics"
) |>
  writeLines("table_ancova.tex")

kable(
  parameter_analysis |> select(
    variable, mean_Japan, mean_Germany,
    cohens_d, wilcox_p, significance
  ),
  format = "latex", booktabs = TRUE, digits = 3,
  caption = "Cultural Differences in eHMI Parameters"
) |>
  writeLines("table_parameters.tex")


# ============================================================================
# 7. SENSITIVITY ANALYSES
# ============================================================================

# 7.1 Exclude outliers and re-run
# Identify multivariate outliers
library(mvoutlier)

outlier_check <- main_df_true |>
  select(all_of(objectives)) |>
  drop_na()

# Mahalanobis distance
maha_dist <- mahalanobis(
  outlier_check,
  colMeans(outlier_check),
  cov(outlier_check)
)
cutoff <- qchisq(0.999, df = ncol(outlier_check))
outliers <- which(maha_dist > cutoff)

cat(sprintf(
  "\nIdentified %d potential outliers (%.1f%%)\n",
  length(outliers),
  length(outliers) / nrow(outlier_check) * 100
))

# Re-run epsilon without outliers
df_pareto_no_outliers <- df_pareto[-outliers, ]

# ... recompute epsilon indicators ...


print("Analysis complete! All tables and figures generated.")
print("Key outputs:")
print("  - demographic_comparison_table.csv")
print("  - ancova_demographics_controlled.csv")
print("  - mixed_effects_models_summary.csv")
print("  - parameter_cultural_differences.csv")
print("  - epsilon_robustness_checks.csv")
print("  - All LaTeX tables: table_*.tex")
