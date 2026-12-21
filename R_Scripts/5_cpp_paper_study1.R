#### CPP Paper: Study 1 (Cross-Sectional Observational Data) ####

# All analyses for Study 1 of Write-Ups/cpp_paper_draft.md, collected from R_Scripts/3_CPP.R (which also holds
# exploratory models the paper does not use). Outputs:
# - Table 1, sample representativeness and weighting          -> Tables/representativeness.html
# - Table 2, weighted support for the 12 policy items          -> Tables/solution_support_means.html
# - Mean support dot plot (the earlier Figure 1, still in the draft) -> Plots/solution_house_price_increase.png
# - Figure 1, differences in predicted probability of support  -> Plots/CPP_plot.png
# - The Figure 1 estimates quoted in the text                  -> Tables/cpp_study1_estimates.csv
source("R_Scripts/2_recodes.R")
pacman::p_load(srvyr,
               gt)

#### Table 1: Sample Representativeness and Weighting ####

# Unweighted %, weighted % and population target % for sex, age, education (2021 Census PUMF) and 2022 vote
# (Elections Ontario). data.6 and the target.* tables come from R_Scripts/2_weight.R, sourced by the data import
representativeness_block <- function(data, var, target_df, characteristic) {
  target_clean <- target_df %>%
    rename(Category = 1) %>%
    transmute(Category = as.character(Category),
              Target   = 100 * target)
  block <- data %>%
    group_by(Category = as.character(.data[[var]])) %>%
    summarise(n_unwtd = n(),
              n_wtd   = sum(weight),
              .groups = "drop") %>%
    mutate(Unweighted = 100 * n_unwtd / sum(n_unwtd),
           Weighted   = 100 * n_wtd / sum(n_wtd)) %>%
    left_join(target_clean, by = "Category") %>%
    transmute(Characteristic = characteristic,
              Category,
              Unweighted,
              Weighted,
              Target,
              Gap = Unweighted - Target)
  return(block)
}

Representativeness <- bind_rows(representativeness_block(data.6, "SEX",      target.sex,       "Sex"),
                                representativeness_block(data.6, "AGE",      target.age,       "Age"),
                                representativeness_block(data.6, "EDU4",     target.edu,       "Education"),
                                representativeness_block(data.6, "VOTE2022", target.vote.2022, "2022 Vote"))

Representativeness

representativeness_gt <- Representativeness %>%
  gt(groupname_col = "Characteristic", rowname_col = "Category") %>%
  fmt_number(columns = c(Unweighted, Weighted, Target, Gap), decimals = 1) %>%
  cols_label(Unweighted = "Unweighted %",
             Weighted   = "Weighted %",
             Target     = "Target %",
             Gap        = "Gap (Unwtd − Target)") %>%
  tab_header(title    = "Sample Representativeness and Weighting Benchmarks",
             subtitle = "Survey distributions vs. 2021 Census PUMF (demographics) and 2022 Ontario election result (vote)") %>%
  tab_source_note(source_note = "Targets: sex, age and education from the 2021 Census PUMF; 2022 vote from Elections Ontario official results, rescaled to the sample's non-voter (NV) share. Gap = unweighted survey % minus target %.")

gtsave(representativeness_gt, filename = "Tables/representativeness.html")

#### Table 2: Weighted Support for the 12 Policy Items ####

# Survey-weighted mean (0 = strongly oppose, 1 = strongly support), weighted SD, design-based 95% CI and
# unweighted N for each item, split at the 0.5 neutral point. † marks items whose CI includes 0.5.
# solution_var_labels comes from R_Scripts/2_recodes.R
Solution_means <- on22 %>%
  select(Q33a_1_x:Q80_6_x, weight) %>%
  pivot_longer(cols = Q33a_1_x:Q80_6_x, names_to = "variable") %>%
  as_survey_design(weights = weight) %>%
  group_by(variable) %>%
  summarize(Average = survey_mean(value, na.rm = TRUE, vartype = "ci"),
            SD      = survey_sd(value, na.rm = TRUE),
            N       = unweighted(sum(!is.na(value)))) %>%
  left_join(solution_var_labels, by = "variable") %>%
  mutate(Support    = factor(if_else(Average >= 0.5, "Net support (≥ 0.5)", "Net opposition (< 0.5)"),
                             levels = c("Net support (≥ 0.5)", "Net opposition (< 0.5)")),
         borderline = Average_low < 0.5 & Average_upp > 0.5,
         Item       = if_else(borderline, paste0(exact_wording, " †"), exact_wording)) %>%
  arrange(Support, desc(Average))

solution_means_gt <- Solution_means %>%
  select(Support, Item, Average, SD, Average_low, Average_upp, N) %>%
  gt(groupname_col = "Support", rowname_col = "Item") %>%
  fmt_number(columns = c(Average, SD, Average_low, Average_upp), decimals = 2) %>%
  fmt_number(columns = N, decimals = 0) %>%
  cols_merge(columns = c(Average_low, Average_upp), pattern = "[{1}, {2}]") %>%
  cols_label(Average     = "Weighted mean",
             SD          = "SD",
             Average_low = "95% CI",
             N           = "N") %>%
  cols_align(align = "left", columns = "Item") %>%
  tab_header(title    = "Support for Housing-Policy Solutions",
             subtitle = "Survey-weighted means on a 0 (strongly oppose) to 1 (strongly support) scale") %>%
  tab_source_note(source_note = paste0("Weighted to the 2021 Census PUMF (sex, age, education) and the 2022 Ontario election result. ",
                                       "Cells show the survey-weighted mean, weighted SD, and design-based 95% CI; N is the unweighted number of respondents. ",
                                       "Items are split at the 0.5 neutral point. † = 95% CI includes 0.5 (support not distinguishable from neutral)."))

gtsave(solution_means_gt, filename = "Tables/solution_support_means.html")

#### Mean Support Dot Plot ####

# The unweighted version shown before Table 2 replaced it; it is still in the draft's Figures and Tables section
solution_plot <- on22 %>%
  select(Q33a_1_x:Q80_6_x) %>%
  pivot_longer(cols = everything(), names_to = "variable") %>%
  left_join(solution_var_labels, by = "variable") %>%
  group_by(label) %>%
  summarize(Average = mean(value, na.rm = TRUE),
            sd      = sd(value, na.rm = TRUE),
            n       = n(),
            se      = sd / sqrt(n)) %>%
  ggplot(aes(x = Average, y = fct_reorder(label, Average))) +
  geom_pointrange(size = 0.2, aes(xmin = Average - (1.96 * se), xmax = Average + (1.96 * se))) +
  geom_vline(xintercept = 0.5, linetype = 4) +
  xlim(c(0, 1)) +
  labs(x = "Score (0 = Strongly Oppose, 1 = Strongly Support)", y = NULL) +
  theme_bw(base_size = 16)

ggsave("Plots/solution_house_price_increase.png", solution_plot, width = 14, height = 8)

#### Figure 1: Partisanship and Housing Status ####

# Support for each item dichotomized (6-10 = support; 0-5 or don't know = not), as *_y_b
on22 <- on22 %>%
  mutate(across(all_of(c(paste0("Q33a_", 1:6, "_y"), paste0("Q80_", 1:6, "_y"))),
                \(x) recode_values(x, "Support" ~ 1, "Not Support" ~ 0),
                .names = "{.col}_b"))

OUTCOME_VARS <- c(paste0("Q33a_", 1:6, "_y_b"), paste0("Q80_", 1:6, "_y_b"))
CONTROLS     <- c("age", "gender", "Degree")

# Not_PC compares PC partisans with all other partisans; non-partisans and weak partisans are NA in
# partisanship (R_Scripts/2_recodes.R), so they drop out of the partisanship models
on22 <- on22 %>%
  mutate(Degree = relevel(factor(Degree), ref = "No degree"),
         Not_PC = ifelse(partisanship != "PC", 1, 0))

# Weighted linear probability models with HC3 errors: partisanship (ref. PC) and housing status
# (ref. Homeowner) in separate models for each of the 12 items
Study1_estimates <- data.frame()
for (outcome in OUTCOME_VARS) {
  mod_partisan <- lm_robust(reformulate(c("Not_PC", CONTROLS), response = outcome),
                            data    = on22,
                            se_type = "HC3",
                            weights = weight)
  mod_housing  <- lm_robust(reformulate(c("Housing_Status", CONTROLS), response = outcome),
                            data    = on22,
                            se_type = "HC3",
                            weights = weight)
  Study1_estimates <- bind_rows(Study1_estimates,
                                tidy(mod_partisan, conf.int = TRUE) %>%
                                  filter(term == "Not_PC") %>%
                                  mutate(Outcome = outcome),
                                tidy(mod_housing, conf.int = TRUE) %>%
                                  filter(term %in% c("Housing_StatusNot aspiring homeowner",
                                                     "Housing_StatusAspiring homeowner",
                                                     "Housing_StatusLandlord")) %>%
                                  mutate(Outcome = outcome))
}

nrow(Study1_estimates)
# 48 tests: 4 contrasts x 12 items

# Benjamini-Hochberg adjustment across the 48 tests, with matching step-up critical values for the CIs
ALPHA <- 0.05
Study1_estimates <- Study1_estimates %>%
  mutate(adj.p_value = p.adjust(p.value, method = "BH"),
         adjusted_Z  = qnorm(1 - (rank(p.value) * ALPHA / n()) / 2),
         significant = adj.p_value < ALPHA)

# Whether each estimate came out consistent with the Table 2 prediction (1) or not (0); drawn as triangles
# and circles in Figure 1
Hypotheses <- data.frame(term       = rep(c("Not_PC",
                                            "Housing_StatusNot aspiring homeowner",
                                            "Housing_StatusAspiring homeowner",
                                            "Housing_StatusLandlord"), each = 12),
                         Outcome    = rep(OUTCOME_VARS, 4),
                         Hypothesis = c(0, 0, 1, 0, 0, 0, 1, 1, 1, 1, 0, 1,   # Not PC
                                        0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 0, 1,   # Satisfied renter
                                        0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1,   # Aspiring homeowner
                                        0, 0, 1, 1, 0, 0, 1, 0, 0, 1, 1, 0))  # Landlord

Study1_estimates <- Study1_estimates %>%
  left_join(Hypotheses, by = c("term", "Outcome"))

ITEM_LABELS <- c("Q33a_1_y_b" = "Increased public investment in affordable housing (1)",
                 "Q33a_2_y_b" = "Introduce a tax on vacant and second homes (2)",
                 "Q33a_3_y_b" = "Increase the non-resident speculation tax on foreign buyers of homes (3)",
                 "Q33a_4_y_b" = "Abolish municipal rules that only allow single family homes (4)",
                 "Q33a_5_y_b" = "Require developers to build 1 affordable home for every 5 new houses or condominium units (5)",
                 "Q33a_6_y_b" = "Make it easier for individual property owners to add housing units (6)",
                 "Q80_1_y_b"  = "Weaken heritage designation rules in municipalities (7)",
                 "Q80_2_y_b"  = "Eliminate density and height restrictions close to transit stations (8)",
                 "Q80_3_y_b"  = "Increasing the supply of housing by building new homes in the next 10 years (9)",
                 "Q80_4_y_b"  = "Establish government loans to help new buyers afford a down payment (10)",
                 "Q80_5_y_b"  = "Eliminate the land transfer tax on home sales (11)",
                 "Q80_6_y_b"  = "Expand rent control (12)")
CONTRAST_LABELS <- c("Not_PC"                               = "Not PC - PC",
                     "Housing_StatusNot aspiring homeowner" = "Satisfied Renter - Homeowner",
                     "Housing_StatusAspiring homeowner"     = "Aspiring homeowner - Homeowner",
                     "Housing_StatusLandlord"               = "Landlord - Homeowner")

Study1_estimates <- Study1_estimates %>%
  mutate(Item     = factor(ITEM_LABELS[Outcome], levels = rev(ITEM_LABELS)),
         Contrast = factor(CONTRAST_LABELS[term], levels = CONTRAST_LABELS))

write_csv(Study1_estimates, "Tables/cpp_study1_estimates.csv")

# Dark points are significant after the BH correction; triangles are consistent with the hypothesis
CPP_plot <- Study1_estimates %>%
  ggplot(aes(x      = estimate,
             y      = Item,
             xmin   = estimate - (std.error * adjusted_Z),
             xmax   = estimate + (std.error * adjusted_Z),
             shape  = as.factor(Hypothesis),
             colour = significant)) +
  facet_wrap(~Contrast, nrow = 1) +
  geom_point(size = 3) +
  geom_linerange(linewidth = 1) +
  scale_colour_manual(values = c("TRUE" = "black", "FALSE" = "grey40")) +
  geom_vline(xintercept = 0, col = "grey20", linetype = 4) +
  labs(x = "Difference in Predicted Probability", y = NULL) +
  theme_bw() +
  theme(legend.position = "none")

ggsave("Plots/CPP_plot.png", CPP_plot, width = 14, height = 5)
