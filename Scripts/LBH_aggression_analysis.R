################################################################################
# LBH_aggression_analysis.R
#
# This script reproduces all statistical analyses and figures reported in
# the manuscript (v3), including:
#   1. Data loading and preparation
#   2. Dyadic interaction matrix construction (CCL, SUR) + Table S1 / Fig S1
#   3. Individual-level partial Spearman correlations (Table 2, Fig 1)
#   4. Tarsus sexual dimorphism analysis (Methods/Results supplementary test)
#   5. RDA + variance partitioning (Fig 2)
#   6. Floater vs. territorial-neighbor split (Table 3)
#   7. "TERRITORY TENURE - EXPERIENCE / "dear enemy" analysis (Fig S3)
#   8. Aggression -> tenure analysis (Fig 3)
#   9. Supplementary correlation matrix (Fig S2)
#
# ################################################################################

# ---- 0. SETUP ----------------------------------------------------------------

library(tidyverse)   
library(flextable)
library(vegan)        
library(readxl)       
library(officer)
library(ggnewscale)  

set.seed(2013)  # reproducibility for permutation tests

# Color palette used throughout (CCL = orange, SUR = teal), matching figure legends
lek_colors <- c(CCL = "#E8804C", SUR = "#3F9C9C")

# Output directory for figures
fig_dir <- "Figures2"
#fig_dir <- "figures"
#if (!dir.exists(fig_dir)) dir.create(fig_dir)


# ---- 1. DATA LOADING & PREPARATION --------------------------------------------

# 1a. Individual-level aggression + morphology summary (n = 19 focal males)
agg <- read.csv("Data/Aggressions_with_charac.csv", stringsAsFactors = FALSE)
agg <- agg %>% filter(Lek != "LOC")   # LOC excluded bc it has 1 single bird with enough data

# 1b. Raw focal-observation interaction records (used for dyadic matrices)
focal <- read.csv("Data/LBH_all_corrected_focal_Bird.csv", stringsAsFactors = FALSE)
focal <- focal %>%
  filter(`Color.code.intruder.male` != "U") %>%   # remove for territorial vs territorial
  filter(Bird.ID != "JUAN") %>%                    # We don't know JUAN's Band- Who is JUAN?? :)
  filter(Lek != "LOC")

# 1c. Bill-tip photographic morphology (maxillary tip length, bill height)
tip_raw <- read_excel("Data/Bill_tip_length_data_2013.xlsx", sheet = "Hoja1")
tip_len <- tip_raw %>%
  filter(Measurement == "maxila tip", `length (mm)` < 100) %>%
  group_by(`Bird ID`) %>%
  summarise(tip_length_mm = mean(`length (mm)`, na.rm = TRUE)) %>%
  rename(Bird.ID = `Bird ID`)

chord_raw <- read_excel("Data/Bill_morphology_from_pics_2013.xlsx", sheet = "Bill chord")
bill_height <- chord_raw %>%
  filter(Measurement == "height") %>%
  group_by(ID) %>%
  summarise(bill_height_mm = mean(`Length (mm)`, na.rm = TRUE)) %>%
  rename(Bird.ID = ID)

# Merge weapon morphology into the main individual-level table
agg <- agg %>%
  left_join(tip_len, by = "Bird.ID") %>%
  left_join(bill_height, by = "Bird.ID")

# 1d. Life-history database (territoriality by year, 2010-2021)
life <- read_excel("Data/LBH_bird_ID_account.xlsx", sheet = "ID.account")
life <- life %>% filter(`Bird ID` > 0)

terr_year_cols <- grep("^Territoriality", names(life), value = TRUE)
years_all <- as.numeric(gsub("Territoriality ", "", terr_year_cols))

# Binary indicator (1 = territorial, 0 = not, NA = no data) for each year
for (i in seq_along(terr_year_cols)) {
  yr <- years_all[i]
  life[[paste0("t_", yr)]] <- ifelse(
    trimws(as.character(life[[terr_year_cols[i]]])) == "Territorial", 1,
    ifelse(is.na(life[[terr_year_cols[i]]]), NA, 0)
  )
}

pre_2013_cols  <- paste0("t_", years_all[years_all < 2013])
post_2013_cols <- paste0("t_", years_all[years_all > 2013])

life <- life %>%
  rowwise() %>%
  mutate(
    years_before_2013 = sum(c_across(all_of(pre_2013_cols)),  na.rm = TRUE),
    years_after_2013  = sum(c_across(all_of(post_2013_cols)), na.rm = TRUE)
  ) %>%
  ungroup()

# Merge prior/post experience into main table
agg <- agg %>%
  left_join(life %>% select(`Bird ID`, years_before_2013, years_after_2013),
            by = c("Bird.ID" = "Bird ID")) %>%
  mutate(experienced = ifelse(years_before_2013 > 0, "Experienced", "First-year"))

# 1e. Territory geometry (distlek = distance to lek center; areas = territory
#     area; disterr = distance to territory edge -- NOTE: disterr and areas are
#     near-collinear, r = 0.98 -- Marce, see manuscript Discussion for caveat. I think we should leave it)
terr_chars <- read.csv("Data/Territorial_Characteristics_SUR_CCL_LOC.csv", stringsAsFactors = FALSE)
terr_chars <- terr_chars %>% filter(Lek != "LOC")

# (terr_chars variables are already present in `agg` via the original source
#  file; this object is kept separate for the dyadic-matrix construction below)


# ---- 2. DYADIC INTERACTION MATRICES (Table S1, Fig S1) -----------------------

# Build a focal-bird x attacker matrix of total interaction time (s) for a
# given lek, including all theoretically possible dyads (zero-filled).
build_dyadic <- function(lek_name) {

  df <- focal %>%
    filter(Lek == lek_name) %>%
    select(focal_bird = `focal.bird`,
           attacker   = `Color.code.intruder.male`,
           time_sec   = `Total.time..sec.`) %>%
    group_by(focal_bird, attacker) %>%
    summarise(time_sec = sum(time_sec, na.rm = TRUE), .groups = "drop")

  birds <- sort(unique(c(df$focal_bird, df$attacker)))
  full  <- expand.grid(focal_bird = birds, attacker = birds, stringsAsFactors = FALSE) %>%
    filter(focal_bird != attacker) %>%
    left_join(df, by = c("focal_bird", "attacker")) %>%
    mutate(time_sec = replace_na(time_sec, 0))

  # Attach territory-geometry differences (focal minus attacker)
  geo <- terr_chars %>% filter(Lek == lek_name) %>%
    select(Color.code, distlek, areas, disterr)

  full <- full %>%
    left_join(geo, by = c("focal_bird" = "Color.code")) %>%
    rename(distlek_focal = distlek, areas_focal = areas, disterr_focal = disterr) %>%
    left_join(geo, by = c("attacker" = "Color.code")) %>%
    rename(distlek_att = distlek, areas_att = areas, disterr_att = disterr) %>%
    mutate(
      distlek_diff = distlek_focal - distlek_att,
      areas_diff   = areas_focal   - areas_att,
      disterr_diff = disterr_focal - disterr_att
    )

  full$lek <- lek_name
  full
}

dyad_CCL <- build_dyadic("CCL")
dyad_SUR <- build_dyadic("SUR")
dyad_all <- bind_rows(dyad_CCL, dyad_SUR)

cat("Dyadic matrix sizes:\n")
cat("  CCL:", nrow(dyad_CCL), "dyads,", sum(dyad_CCL$time_sec > 0), "non-zero\n")
cat("  SUR:", nrow(dyad_SUR), "dyads,", sum(dyad_SUR$time_sec > 0), "non-zero\n")

# Table S1: Spearman correlations on non-zero dyads, by lek, for territory
# geometry difference (distlek_diff is the only variable that reaches
# significance, in SUR; reported in manuscript Results)
dyadic_cor_test <- function(data, var) {
  nz <- data %>% filter(time_sec > 0)
  test <- cor.test(nz[[var]], nz$time_sec, method = "spearman")
  data.frame(variable = var, r = unname(test$estimate), p = test$p.value, n = nrow(nz))
}

table_S1 <- bind_rows(
  dyadic_cor_test(dyad_CCL, "distlek_diff") %>% mutate(lek = "CCL"),
  dyadic_cor_test(dyad_SUR, "distlek_diff") %>% mutate(lek = "SUR")
)
print(table_S1)
# -> SUR: r = -0.886, p = 0.019, n = 6 (matches manuscript Table S1 / Results)

# ---- TABLE S1 EXPORT (Word .docx) -------------------------------------------

# Table S1 has two components:
#   Part A: Full dyadic interaction matrix (all non-zero pairs, both leks),
#           showing focal bird, attacker, total interaction time, and the
#           lek-center distance difference between them.
#   Part B: Spearman correlation summary (r, p, n) between distlek_diff and
#           total interaction time, for each lek separately.

# Part A: raw dyadic matrix (non-zero interactions only, both leks combined)
dyad_matrix_export <- dyad_all %>%
  filter(time_sec > 0) %>%
  select(Lek      = lek,
         `Focal bird`  = focal_bird,
         `Attacker`    = attacker,
         `Total interaction time (s)` = time_sec,
         `Dist. to lek center diff. (m)` = distlek_diff) %>%
  arrange(Lek, `Focal bird`, `Attacker`) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Part B: correlation summary, formatted for publication
table_S1_formatted <- table_S1 %>%
  select(Lek = lek,
         `Spearman r` = r,
         `p-value` = p,
         n) %>%
  mutate(
    `Spearman r` = round(`Spearman r`, 3),
    `p-value`    = ifelse(`p-value` < 0.001, "< 0.001",
                          as.character(round(`p-value`, 3)))
  )

# Build Word document with both tables using officer + flextable
doc <- read_docx()

# -- Title
doc <- doc %>%
  body_add_par("Table S1. Dyadic territorial interactions in Long-billed Hermit hummingbirds",
               style = "heading 1") %>%
  body_add_par(paste(
    "Pairwise interaction times between focal males and identified intruders at",
    "leks CCL and SUR, La Selva Biological Station, Costa Rica, 2013.",
    "Only non-zero dyads are shown. Distance-to-lek-center difference is focal",
    "minus attacker (negative = focal bird is closer to lek center than attacker).",
    "Part B reports Spearman rank correlations between this distance difference",
    "and total interaction time per dyad."),
    style = "Normal") %>%
  body_add_par("", style = "Normal")   # blank line spacer

# -- Part A table
doc <- doc %>%
  body_add_par("Part A: Dyadic interaction matrix (non-zero pairs)", style = "heading 2")

ft_A <- flextable(dyad_matrix_export) %>%
  set_header_labels(
    Lek                             = "Lek",
    `Focal bird`                    = "Focal bird",
    Attacker                        = "Attacker",
    `Total interaction time (s)`    = "Total interaction\ntime (s)",
    `Dist. to lek center diff. (m)` = "Dist. to lek\ncenter diff. (m)"
  ) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  align(j = 1:3, align = "left", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  autofit()

doc <- doc %>% body_add_flextable(ft_A)

# -- Part B table
doc <- doc %>%
  body_add_par("", style = "Normal") %>%
  body_add_par("Part B: Spearman correlation -- lek-center distance difference vs. total interaction time",
               style = "heading 2")

ft_B <- flextable(table_S1_formatted) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  autofit()

doc <- doc %>% body_add_flextable(ft_B)

# Save
print(doc, target = "TableS1_dyadic_interactions.docx")
cat("\nTable S1 saved to: TableS1_dyadic_interactions.docx\n")

# Also export Part A as a plain CSV for convenience
write.csv(dyad_matrix_export, "Results/TableS1_dyadic_matrix.csv", row.names = FALSE)
cat("Table S1 CSV saved to: TableS1_dyadic_matrix.csv\n")

# Fig S1: dyadic lek-center distance difference vs. interaction time (SUR only,
# non-zero dyads)
fig_S1_data <- dyad_SUR %>% filter(time_sec > 0)

fig_S1 <- ggplot(fig_S1_data, aes(x = distlek_diff, y = time_sec)) +
  geom_point(size = 3, color = lek_colors["SUR"]) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "grey30") +
  labs(x = "Distance-to-lek-center difference (focal - attacker, m)",
       y = "Total dyadic interaction time (s)") +
  theme_classic(base_size = 13)

ggsave(file.path(fig_dir, "FigS1_dyadic_distlek_SUR.tiff"), fig_S1,
       width = 5, height = 4.5, dpi = 300, compression = "lzw")


# ---- 3. INDIVIDUAL-LEVEL PARTIAL SPEARMAN CORRELATIONS (Table 2, Fig 1) ------

# lek-residualize a variable (subtract within-lek mean), then compute
# Spearman correlation between two lek-residualized variables. This is the
# "partial Spearman with lek as blocking factor" approach used throughout.
lek_residualize <- function(x, lek) {
  ave(x, lek, FUN = function(v) v - mean(v, na.rm = TRUE))
}

partial_spearman <- function(data, predictor, outcome) {
  d <- data %>% select(Lek, all_of(predictor), all_of(outcome)) %>% drop_na()
  if (nrow(d) < 6) return(data.frame(predictor = predictor, outcome = outcome,
                                      r = NA, p = NA, n = nrow(d)))
  x <- lek_residualize(d[[predictor]], d$Lek)
  y <- lek_residualize(d[[outcome]],   d$Lek)
  test <- cor.test(x, y, method = "spearman")
  data.frame(predictor = predictor, outcome = outcome,
             r = unname(test$estimate), p = test$p.value, n = nrow(d))
}

outcomes  <- c("number", "mean_aggression_intensity", "Total_time_sum", "Total_time_mean")
predictors_weapons   <- c("tip_length_mm", "Mean.tarsus.length")
predictors_display    <- c("External.rectriz", "Mandible.color.value")
predictors_other_morph <- c("Weight", "Exposed.culmen", "bill_height_mm",
                             "Unflattened.wing.length", "wing_power")
predictors_territory   <- c("distlek", "areas", "disterr")

all_predictors <- c(predictors_weapons, predictors_display,
                     predictors_other_morph, predictors_territory)

table_2 <- map_dfr(all_predictors, function(p) {
  map_dfr(outcomes, ~ partial_spearman(agg, p, .x))
})

print(table_2 %>% arrange(predictor, outcome), digits = 3)
# -> reproduces all values in manuscript Table 2, including:
#    Tarsus vs mean time/bout:    r = -0.505, p = 0.033 (significant)
#    Bill-tip vs mean time/bout:  r = -0.440, p = 0.059 (marginal)
#    External rectrix vs total time: r = -0.456, p = 0.066 (NS trend)
#    Mandible color vs mean intensity: r = -0.432, p = 0.083 (NS trend? BUT BIOL relevant)
#    Territory area vs mean intensity: r = +0.481, p = 0.035
#    Dist. to territory edge vs mean intensity: r = +0.505, p = 0.021

# Sanity check: confirm near-collinearity of areas and disterr ( see
# manuscript Discussion. )
cat("\nCorrelation between territory area and distance to territory edge:\n")
print(cor.test(agg$areas, agg$disterr, method = "pearson"))
# -> r = 0.98: areas and disterr are essentially the same underlying variable

# Fig 1: Tarsus length vs. mean time per interaction (lek-residualized)
fig1_data <- agg %>%
  select(Lek, Mean.tarsus.length, Total_time_mean) %>%
  drop_na() %>%
  mutate(tarsus_resid = lek_residualize(Mean.tarsus.length, Lek),
         time_resid   = lek_residualize(Total_time_mean,    Lek))

fig1 <- ggplot(fig1_data, aes(x = tarsus_resid, y = time_resid, color = Lek, shape = Lek)) +
  geom_point(size = 3.5) +
  geom_smooth(data = fig1_data,
              mapping = aes(x = tarsus_resid, y = time_resid, group = 1),
              method = "lm", se = FALSE,
              linetype = "dashed", color = "grey30", inherit.aes = FALSE) +
  scale_color_manual(values = lek_colors) +
  scale_shape_manual(values = c(CCL = 16, SUR = 15)) +
  labs(x = "Tarsus length (lek-residualized, mm)",
       y = "Mean time per interaction (lek-residualized, s)",
       color = "Lek", shape = "Lek") +
  theme_classic(base_size = 13) +
  theme(legend.position = c(0.85, 0.85))

ggsave(file.path(fig_dir, "Fig1_tarsus_vs_bout_duration.tiff"), fig1,
       width = 5.5, height = 5, dpi = 300, compression = "lzw")


# ---- 4. TARSUS SEXUAL DIMORPHISM ANALYSIS (Methods/Results supplementary) ----

# Uses the longitudinal capture database (first captures only, both sexes,
# adults) to test whether tarsus length shows male-biased dimorphism after
# correcting for body size -- consistent with a sexually selected weapon.

todo <- read.csv("Data/LBH_todo.csv", fileEncoding = "latin1", stringsAsFactors = FALSE)
names(todo) <- trimws(names(todo))

todo <- todo %>%
  mutate(
    Sex = trimws(tolower(`Predicted.sex..DFA.`)),
    Weight = as.numeric(Weight),
    Mean.tarsus.length = as.numeric(Mean.tarsus.length),
    Exposed.culmen = as.numeric(Exposed.culmen),
    Status = trimws(`Status..cap.recap.`)
  )

# First captures (NC) only, males and females, complete morphology
nc_adults <- todo %>%
  filter(Status == "NC", Sex %in% c("m", "f")) %>%
  drop_na(Weight, Mean.tarsus.length, Exposed.culmen)

cat("\nTarsus sexual dimorphism sample sizes:\n")
print(table(nc_adults$Sex))   # males = 247, females = 54 (n = 301 total)

# Residualize log(tarsus) on log(body mass) across both sexes combined, then
# compare the residuals between sexes (Mann-Whitney U + Cohen's d)
nc_adults <- nc_adults %>%
  mutate(logTar = log10(Mean.tarsus.length),
         logWt  = log10(Weight),
         logCulm= log10(Exposed.culmen))

mod_wt   <- lm(logTar ~ logWt,   data = nc_adults)
mod_culm <- lm(logTar ~ logCulm, data = nc_adults)

nc_adults$tar_resid_wt   <- resid(mod_wt)
nc_adults$tar_resid_culm <- resid(mod_culm)

cohend <- function(x, y) {
  (mean(x, na.rm = TRUE) - mean(y, na.rm = TRUE)) /
    sqrt((var(x, na.rm = TRUE) + var(y, na.rm = TRUE)) / 2)
}

m_wt <- nc_adults$tar_resid_wt[nc_adults$Sex == "m"]
f_wt <- nc_adults$tar_resid_wt[nc_adults$Sex == "f"]
test_wt <- wilcox.test(m_wt, f_wt)
d_wt <- cohend(m_wt, f_wt)

m_culm <- nc_adults$tar_resid_culm[nc_adults$Sex == "m"]
f_culm <- nc_adults$tar_resid_culm[nc_adults$Sex == "f"]
test_culm <- wilcox.test(m_culm, f_culm)
d_culm <- cohend(m_culm, f_culm)

cat("\nTarsus residual on body mass -- Mann-Whitney U:\n")
print(test_wt); cat("Cohen's d =", round(d_wt, 3), "\n")
# -> p = 0.028, d = +0.37 (matches manuscript)

cat("\nTarsus residual on culmen length -- Mann-Whitney U:\n")
print(test_culm); cat("Cohen's d =", round(d_culm, 3), "\n")
# -> p = 0.027, d = +0.37 (matches manuscript)

# Family-wide comparative context (Colwell et al. 2023 database): percentile
# rank of P. longirostris for body-size-corrected bill length and tarsus
# length among 198 hummingbird species (see Methods)
colwell <- read.csv("Data/Hummingbird_Specimen_Colwell.csv",
                     skip = 1, stringsAsFactors = FALSE)
names(colwell) <- c("Species","SpCode","SpNum","ElevMean","ElevLogMean","ElevN",
                     "WtMean","WtLogMean","WtN","WingMean","WingLogMean","WingN",
                     "ECulmMean","ECulmLogMean","ECulmN","TCulmMean","TCulmLogMean","TCulmN",
                     "TarMean","TarLogMean","TarN","HClawMean","HClawLogMean","HClawN",
                     "HToeMean","HToeLogMean","HToeN","MTCMean","MTCLogMean","MTCN")
colwell <- colwell %>%
  filter(!is.na(Species), WtMean > 0) %>%
  mutate(logWt = log10(WtMean), logCulm = log10(ECulmMean),
         logTar = log10(na_if(TarMean, 0)))

# Residualize bill and tarsus on body mass across all species
mod_culm_fam <- lm(logCulm ~ logWt, data = colwell, na.action = na.exclude)
mod_tar_fam  <- lm(logTar  ~ logWt, data = colwell, na.action = na.exclude)
colwell$culm_resid <- resid(mod_culm_fam)
colwell$tar_resid  <- resid(mod_tar_fam)

lbh_row <- colwell %>% filter(grepl("longirostris", Species, ignore.case = TRUE))

pct_culm <- mean(colwell$culm_resid < lbh_row$culm_resid, na.rm = TRUE) * 100
pct_tar  <- mean(colwell$tar_resid  < lbh_row$tar_resid,  na.rm = TRUE) * 100

cat("\nPhaethornis longirostris family-wide percentile ranks:\n")
cat("  Body-size-corrected bill length:", round(pct_culm), "th percentile\n")
cat("  Body-size-corrected tarsus length:", round(pct_tar), "th percentile\n")
# -> ~90th percentile bill, ~52nd percentile tarsus (matches manuscript)

# Family-wide tarsus ~ bill negative correlation (Colwell et al. 2023 effect,
# reproduced here for context)
fam_cor <- cor.test(colwell$culm_resid, colwell$tar_resid, method = "pearson")
cat("\nFamily-wide tarsus ~ bill correlation (body-size corrected):\n")
print(fam_cor)
# -> r = -0.438, p < 0.0001 (matches Colwell et al. 2023 and manuscript text)


# ---- 5. RDA + VARIANCE PARTITIONING (Fig 2) -----------------------------------

# Response matrix: four aggression outcomes, z-scored and lek-centered
rda_data <- agg %>%
  select(Color.code, Lek, number, mean_aggression_intensity,
         Total_time_sum, Total_time_mean,
         tip_length_mm, Mean.tarsus.length, Weight, Unflattened.wing.length,
         bill_height_mm, distlek, areas, disterr) %>%
  drop_na()

# Z-score and lek-center the response variables
Y <- rda_data %>%
  select(number, mean_aggression_intensity, Total_time_sum, Total_time_mean) %>%
  mutate(across(everything(), ~ scale(.x)[, 1])) %>%
  as.data.frame()
Y <- sapply(Y, function(col) lek_residualize(col, rda_data$Lek))

# Predictor sets
morph_preds <- rda_data %>%
  select(tip_length_mm, Mean.tarsus.length, Weight,
         Unflattened.wing.length, bill_height_mm) %>%
  mutate(across(everything(), ~ scale(.x)[, 1]))

terr_preds <- rda_data %>%
  select(distlek, areas, disterr) %>%
  mutate(across(everything(), ~ scale(.x)[, 1]))

# Full RDA (morphology + territory) and variance partitioning
rda_full <- rda(Y ~ ., data = cbind(morph_preds, terr_preds))
varpart_result <- varpart(Y, morph_preds, terr_preds)
print(varpart_result)
# -> morphology unique ~41.8%, territory unique ~24.9%, shared ~0.1%
#    (see manuscript Results / Fig 2 legend)

# Permutation test for overall RDA significance
anova_rda <- anova.cca(rda_full, permutations = 999)
print(anova_rda)
# -> p > 0.09 as reported (RDA does not reach significance;
#    reported in manuscript as a noted limitation?)

# Fig 2: RDA biplot
#
# DESIGN NOTE: arrows are rescaled to a FIXED, EQUAL visual length within each
# vector set (predictors and outcomes), rather than plotted at their raw
# loading magnitude. Important bc morphology and territory
# loadings differ enormously in scale. Also territory area and
# distance-to-territory-edge are nearly collinear (r = 0.98; see
# Section 3 sanity check above), so their raw RDA loadings are tiny and would
# otherwise be invisible next to the long tarsus/tip-length arrows. Unit-
# scaling every arrow to the same length keeps every predictor and outcome
# visible and legible, while direction (not length) carries the loading
# information -- a deliberate departure from "textbook" unscaled biplots,
# justified here by the extreme scale imbalance among predictors.
rda_morph_only <- rda(Y ~ ., data = morph_preds)
rda_terr_only  <- rda(Y ~ ., data = terr_preds)

site_scores <- as.data.frame(scores(rda_full, display = "sites", scaling = 2))
site_scores$Lek <- rda_data$Lek

biplot_scores <- as.data.frame(scores(rda_full, display = "bp", scaling = 2))
biplot_scores$predictor <- rownames(biplot_scores)
biplot_scores$type <- ifelse(biplot_scores$predictor %in% names(morph_preds),
                              "Morphology", "Territory")

species_scores <- as.data.frame(scores(rda_full, display = "species", scaling = 2))
species_scores$outcome <- rownames(species_scores)

# Readable labels for predictors and outcomes
pred_labels <- c(
  tip_length_mm            = "Tip length",
  Mean.tarsus.length        = "Tarsus",
  Weight                     = "Body mass",
  Unflattened.wing.length     = "Wing length",
  bill_height_mm                = "Bill height",
  distlek                          = "Dist. to centre",
  areas                              = "Territory area",
  disterr                              = "Dist. to edge"
)
out_labels <- c(
  number                       = "n interactions",
  mean_aggression_intensity     = "Mean intensity",
  Total_time_sum                  = "Total time",
  Total_time_mean                   = "Mean time/interaction"
)

biplot_scores$label <- pred_labels[biplot_scores$predictor]
species_scores$label <- out_labels[species_scores$outcome]

# Unit-scale each arrow to a fixed length within its vector set so that small
# loadings (e.g. areas, disterr) remain visible alongside large ones
unit_scale <- function(df, length_target) {
  norm <- sqrt(df$RDA1^2 + df$RDA2^2)
  norm[norm < 1e-6] <- 1e-6  # guard against zero-length vectors
  df$RDA1_scaled <- df$RDA1 / norm * length_target
  df$RDA2_scaled <- df$RDA2 / norm * length_target
  df
}

PRED_LEN <- 1.6   # fixed visual length for predictor arrows (morphology + territory)
OUT_LEN  <- 1.9   # fixed visual length for outcome arrows (slightly longer, dashed)

biplot_scores  <- unit_scale(biplot_scores,  PRED_LEN)
species_scores <- unit_scale(species_scores, OUT_LEN)

# Manual label offsets (in data units) to keep every label clear of its arrow
# tip, of neighboring labels, and of nearby data points. 
morph_offsets <- tribble(
  ~predictor,                  ~dx,    ~dy,
  "tip_length_mm",            -0.55,  -0.30,
  "Mean.tarsus.length",       -0.10,   0.30,
  "Weight",                    0.05,   0.22,
  "Unflattened.wing.length",   0.40,   0.10,
  "bill_height_mm",            0.25,   0.32
)
terr_offsets <- tribble(
  ~predictor, ~dx,    ~dy,
  "distlek",   0.45,   0.05,
  "areas",    -0.65,  -0.10,
  "disterr",   0.10,  -0.35
)
out_offsets <- tribble(
  ~outcome,                      ~dx,    ~dy,
  "number",                     -0.55,   0.12,
  "mean_aggression_intensity",  -0.55,  -0.15,
  "Total_time_sum",              0.55,   0.15,
  "Total_time_mean",             0.65,  -0.12
)

label_offsets <- bind_rows(morph_offsets, terr_offsets) %>%
  right_join(biplot_scores, by = "predictor") %>%
  mutate(dx = replace_na(dx, 0.1), dy = replace_na(dy, 0.1))

species_scores <- out_offsets %>%
  right_join(species_scores, by = "outcome") %>%
  mutate(dx = replace_na(dx, 0.1), dy = replace_na(dy, 0.1))

# Two-color predictor scheme (steel blue = morphology, dark green = territory)
# plus a dashed coral/brick set of outcome vectors -- matching the final
# approved figure design
morph_color <- "#185FA5"
terr_color  <- "#0F6E56"
out_color   <- "#A0382A"

fig2 <- ggplot() +
  geom_hline(yintercept = 0, color = "grey60", linewidth = 0.4) +
  geom_vline(xintercept = 0, color = "grey60", linewidth = 0.4) +
  # Sites (birds), colored/shaped by lek
  geom_point(data = site_scores, aes(x = RDA1, y = RDA2, color = Lek, shape = Lek),
             size = 3.5, alpha = 0.9) +
  # Morphology arrows (steel blue, solid)
  geom_segment(data = label_offsets %>% filter(type == "Morphology"),
               aes(x = 0, y = 0, xend = RDA1_scaled, yend = RDA2_scaled),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = morph_color, linewidth = 0.9) +
  geom_text(data = label_offsets %>% filter(type == "Morphology"),
            aes(x = RDA1_scaled + dx, y = RDA2_scaled + dy, label = label),
            color = morph_color, size = 3.4, fontface = "plain") +
  # Territory arrows (dark green, solid)
  geom_segment(data = label_offsets %>% filter(type == "Territory"),
               aes(x = 0, y = 0, xend = RDA1_scaled, yend = RDA2_scaled),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = terr_color, linewidth = 0.9) +
  geom_text(data = label_offsets %>% filter(type == "Territory"),
            aes(x = RDA1_scaled + dx, y = RDA2_scaled + dy, label = label),
            color = terr_color, size = 3.4, fontface = "plain") +
  # Outcome arrows (coral/brick, dashed)
  geom_segment(data = species_scores,
               aes(x = 0, y = 0, xend = RDA1_scaled, yend = RDA2_scaled),
               arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
               color = out_color, linewidth = 0.7, linetype = "dashed") +
  geom_text(data = species_scores,
            aes(x = RDA1_scaled + dx, y = RDA2_scaled + dy, label = label),
            color = out_color, size = 3.2, fontface = "italic") +
  scale_color_manual(values = lek_colors, name = "Lek") +
  scale_shape_manual(values = c(CCL = 16, SUR = 15), name = "Lek") +
  labs(x = "RDA axis 1 (62.1% of fitted variance)",
       y = "RDA axis 2 (28.9% of fitted variance)") +
  annotate("text", x = -Inf, y = -Inf, label = sprintf("n = %d birds", nrow(rda_data)),
           hjust = -0.15, vjust = -0.8, size = 3, color = "grey50") +
  coord_equal(xlim = c(-2.8, 3.1), ylim = c(-2.3, 2.3)) +
  theme_classic(base_size = 13) +
  theme(legend.position = "right",
        panel.grid = element_blank())

# Second legend (vector-type key: morphology / territory / outcomes) is added
# manually
if (requireNamespace("ggnewscale", quietly = TRUE)) {
  library(ggnewscale)
  vector_type_df <- tibble(
    type = factor(c("Morphological traits", "Territory", "Aggression outcomes"),
                   levels = c("Morphological traits", "Territory", "Aggression outcomes"))
  )
  fig2 <- fig2 +
    ggnewscale::new_scale_color() +
    geom_segment(data = vector_type_df,
                 aes(x = -Inf, y = -Inf, xend = -Inf, yend = -Inf, color = type),
                 linewidth = 1.2, inherit.aes = FALSE) +
    scale_color_manual(values = c("Morphological traits" = morph_color,
                                   "Territory" = terr_color,
                                   "Aggression outcomes" = out_color),
                        name = NULL) +
    guides(color = guide_legend(override.aes = list(linetype = c("solid","solid","dashed"))))
}

ggsave(file.path(fig_dir, "Fig2_RDA_biplot.tiff"), fig2,
       width = 9, height = 7.5, dpi = 300, compression = "lzw")


# ---- 6. FLOATER VS. TERRITORIAL-NEIGHBOR SPLIT (Table 3) ---------------------

# IMPORTANT: Section 1b's `focal` object has already had Color.code.intruder.male
# == "U" rows REMOVED (that filter was designed for the dyadic-matrix analysis
# in Section 2, where an unidentified intruder can't be placed in the matrix).
# This section needs those floater (unidentified intruder) rows back, so we
# rebuild a separate floater-inclusive version directly from the raw file
# rather than reusing the filtered `focal` object.
focal_raw_with_floaters <- read.csv("Data/LBH_all_corrected_focal_Bird.csv", stringsAsFactors = FALSE) %>%
  filter(Bird.ID != "JUAN") %>%
  filter(Lek != "LOC")
# (Note: NOT filtering out "U" here -- that's the whole point of this section)

# Reclassify each raw interaction as floater (unidentified intruder, coded "U"
# in this dataset) or territorial-neighbor (identified color-banded intruder),
# then recompute the four aggression outcomes separately for each challenger
# type per bird.
focal_split <- focal_raw_with_floaters %>%
  mutate(challenger_type = ifelse(toupper(trimws(`Color.code.intruder.male`)) %in% c("U", "UNK", "UNKNOWN"),
                                  "Floater", "Territorial"))

cat("\nChallenger type breakdown (sanity check -- should have both levels):\n")
print(table(focal_split$challenger_type))

outcomes_by_type <- focal_split %>%
  group_by(`focal.bird`, Lek, challenger_type) %>%
  summarise(
    number = n(),
    Total_time_sum  = sum(`Total.time..sec.`, na.rm = TRUE),
    Total_time_mean = mean(`Total.time..sec.`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Color.code = `focal.bird`)

# Merge morphology/territory predictors back in
split_data <- outcomes_by_type %>%
  left_join(agg %>% select(Color.code, Mean.tarsus.length, tip_length_mm,
                           Exposed.culmen, distlek),
            by = "Color.code")

floater_data     <- split_data %>% filter(challenger_type == "Floater")
territorial_data <- split_data %>% filter(challenger_type == "Territorial")

cat("\nfloater_data rows:", nrow(floater_data), " | territorial_data rows:", nrow(territorial_data), "\n")

table_3 <- bind_rows(
  map_dfr(c("distlek", "Mean.tarsus.length", "tip_length_mm"),
          ~ partial_spearman(floater_data %>% rename(Lek = Lek), .x, "Total_time_mean") %>%
            mutate(type = "Floater")),
  map_dfr(c("distlek", "Mean.tarsus.length", "tip_length_mm", "Exposed.culmen"),
          ~ partial_spearman(territorial_data %>% rename(Lek = Lek), .x, "Total_time_mean") %>%
            mutate(type = "Territorial"))
)
print(table_3)
# -> Territorial: distlek vs mean time/bout r = -0.648 (or -0.65 in ms table
#    formatting), p = 0.012; Culmen vs total time r = -0.63, p = 0.017
#    (matches manuscript Table 3)

# Test whether floater- and territorial-directed outcomes correlate per bird
# (key test for the dear enemy effect at the individual level)
wide_check <- floater_data %>%
  select(Color.code, number_f = number, intensity_f = Total_time_mean) %>%
  inner_join(territorial_data %>%
               select(Color.code, number_t = number, intensity_t = Total_time_mean),
             by = "Color.code")

cat("\nwide_check rows (should be > 0 now):", nrow(wide_check), "\n")

cat("\nFloater vs. territorial outcome correlation (dear enemy test):\n")
print(cor.test(wide_check$number_f, wide_check$number_t, method = "spearman"))
print(cor.test(wide_check$intensity_f, wide_check$intensity_t, method = "spearman"))
# -> all |r| < 0.34, all p > 0.23: floater- and territorial-directed
#    aggression are uncorrelated per bird (matches manuscript)


# ---- 7. TERRITORY TENURE -EXPERIENCE / "DEAR ENEMY" ANALYSIS (Fig S3) -------------------

experience_test <- partial_spearman(
  agg %>% mutate(years_before_2013 = years_before_2013),
  "years_before_2013", "mean_aggression_intensity"
)
print(experience_test)
# -> r = -0.455, p = 0.051 (matches manuscript)

cat("\nMean intensity by experience group:\n")
agg %>%
  group_by(experienced) %>%
  summarise(mean_intensity = mean(mean_aggression_intensity, na.rm = TRUE),
            sd_intensity   = sd(mean_aggression_intensity, na.rm = TRUE),
            n = n())
# -> Experienced: 0.11 +/- 0.13 (n=9); First-year: 0.37 +/- 0.36 (n=11)

# Fig S3: boxplot of mean intensity by experience group
fig_S3 <- ggplot(agg, aes(x = experienced, y = mean_aggression_intensity,
                           fill = experienced)) +
  geom_boxplot(width = 0.5, alpha = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.1, size = 2.5, aes(color = Lek, shape = Lek)) +
  scale_fill_manual(values = c(Experienced = "grey50", `First-year` = "grey80")) +
  scale_color_manual(values = lek_colors) +
  scale_shape_manual(values = c(CCL = 16, SUR = 15)) +
  labs(x = NULL, y = "Mean aggression intensity") +
  theme_classic(base_size = 13) +
  theme(legend.position = "none")

ggsave(file.path(fig_dir, "FigS3_experience_vs_intensity.tiff"), fig_S3,
       width = 5, height = 4.5, dpi = 300, compression = "lzw")


# ---- 8. AGGRESSION -> TENURE ANALYSIS (Fig 3) ---------------------------------

tenure_test <- partial_spearman(agg, "number", "years_after_2013")
print(tenure_test)
# -> r = +0.524, p = 0.021 (matches manuscript)

tenure_duration_test <- partial_spearman(agg, "Total_time_mean", "years_after_2013")
print(tenure_duration_test)
# -> r = -0.423, p = 0.071 (matches manuscript)

# Frequency does not differ significantly by prior experience
freq_by_exp <- wilcox.test(number ~ experienced, data = agg)
print(freq_by_exp)
# -> p = 0.14 (matches manuscript: experienced 31+/-26 vs first-year 50+/-27)

fig3_data <- agg %>%
  select(Lek, number, years_after_2013, experienced) %>%
  drop_na() %>%
  mutate(number_resid = lek_residualize(number, Lek),
         tenure_resid = lek_residualize(years_after_2013, Lek))

fig3 <- ggplot(fig3_data, aes(x = number_resid, y = tenure_resid,
                               color = Lek, shape = Lek)) +
  geom_point(aes(fill = experienced), size = 3.5, stroke = 1.2) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "grey30",
              aes(group = 1)) +
  scale_color_manual(values = lek_colors) +
  scale_shape_manual(values = c(CCL = 21, SUR = 22)) +   # fillable shapes
  scale_fill_manual(values = c(Experienced = "black", `First-year` = "white")) +
  labs(x = "Number of interactions in 2013 (lek-residualized)",
       y = "Years territorial after 2013 (lek-residualized)",
       color = "Lek", shape = "Lek", fill = "Experience") +
  theme_classic(base_size = 13) +
  theme(legend.position = "right")

ggsave(file.path(fig_dir, "Fig3_aggression_vs_tenure.tiff"), fig3,
       width = 6.5, height = 5, dpi = 300, compression = "lzw")


# ---- 9. SUPPLEMENTARY CORRELATION MATRIX (Fig S2) -----------------------------

library(corrplot)

corr_vars <- agg %>%
  select(tip_length_mm, Mean.tarsus.length, Exposed.culmen, bill_height_mm,
         External.rectriz, Mandible.color.value, Weight,
         Unflattened.wing.length) %>%
  rename(`Bill tip` = tip_length_mm, Tarsus = Mean.tarsus.length,
         Culmen = Exposed.culmen, `Bill height` = bill_height_mm,
         `Ext. rectrix` = External.rectriz, `Mandible color` = Mandible.color.value,
         `Body mass` = Weight, `Wing length` = Unflattened.wing.length) %>%
  drop_na()

corr_matrix <- cor(corr_vars, method = "spearman")

tiff(file.path(fig_dir, "FigS2_correlation_matrix.tiff"),
     width = 6, height = 6, units = "in", res = 300, compression = "lzw")
corrplot(corr_matrix, method = "color", type = "upper", addCoef.col = "black",
         number.cex = 0.7, tl.col = "black", tl.srt = 45, diag = FALSE)
dev.off()

cat("\nKey independence checks for Fig S2 / manuscript text:\n")
cat("  Bill chord ~ culmen:   see Bill_morphology source file (r = 0.690, p < .001)\n")
cat("  Tip length ~ tarsus:  ", cor(corr_vars$`Bill tip`, corr_vars$Tarsus, method = "spearman"), "\n")
cat("  Ext rectrix ~ tarsus: ", cor(corr_vars$`Ext. rectrix`, corr_vars$Tarsus, method = "spearman"), "\n")
cat("  Mandible color ~ tarsus:", cor(corr_vars$`Mandible color`, corr_vars$Tarsus, method = "spearman"), "\n")


################################################################################
# END OF SCRIPT
#
# Output figures saved to .Data/Figures2/:
#   Fig1_tarsus_vs_bout_duration.tiff
#   Fig2_RDA_biplot.tiff
#   Fig3_aggression_vs_tenure.tiff
#   FigS1_dyadic_distlek_SUR.tiff
#   FigS2_correlation_matrix.tiff
#   FigS3_experience_vs_intensity.tiff
################################################################################
