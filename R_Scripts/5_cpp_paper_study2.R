#### CPP Paper: Study 2 (Densification Experiment) ####

# All analyses for Study 2 of Write-Ups/cpp_paper_draft.md. The models are copied from R_Scripts/6_Experiment.r
# (keep them in sync). Outputs:
# - Table 1, demographics of the experimental groups              -> Tables/Descriptives.png
# - H1 by development type: treatment effects for each type        -> Tables/cpp_study2_h1_by_development.csv
# - Appendix Tables A1-A4, editable in Word                        -> Tables/cpp_study2_appendix_tables.docx
# - The paper's tables for H1b, H2a and H2a2                       -> Tables/cpp_study2_paper_tables.docx
# - Their figures                                                  -> Plots/cpp_study2_h1b.png, _h2a.png, _h2a2.png
# - The effects plotted                                            -> Tables/cpp_study2_paper_effects.csv
# The paper's hypotheses map to these models: H1 = mod_h1b (all types) and mod_h1_by_type (each type),
# H2 (treatment x party ID) = mod_h2a, H3 (adding homeownership) = mod_h2a2.
# Compared with the tables in the CPSA 2025 paper, the appendix tables:
# - use consistent labels ("×" for every interaction, typos fixed, reference categories stated once)
# - trim goodness of fit to N, R², adjusted/marginal/conditional R² and ICC; standard errors are in the notes
# - use the second-order % towers model in Table A2's fourth column (6_Experiment.r reuses mod_h1e_density2)
# - show PC × Community Benefits in Table A4 (its coef_map key in 6_Experiment.r used "×" instead of ":")
# - set NDP as the partisanship reference (2_recodes.R now orders PC first)
# The numbers come from the current pipeline: 1_data_import.R applies the pre-registered straightlining
# exclusion, and 2_recodes.R codes respondents with no party ID or lean as missing rather than "Other"
source("R_Scripts/0_Functions.R")
source("R_Scripts/2_recodes.R")
pacman::p_load(flextable,
               officer,
               ggcustom)

OUTPUT_FILE <- "Tables/cpp_study2_appendix_tables.docx"

#### Variables ####

REG_VARS <- c("Experimental_Group", "Development")
CONTROLS <- c("age", "male", "income", "Degree")

on22_stacked <- on22_stacked %>%
  mutate(partisanship        = relevel(factor(partisanship), ref = "NDP"),
         # binary support for the H1c logit
         Support_development = case_when(Development_Support < 0.5 ~ 0,
                                         Development_Support >= 0.5 ~ 1),
         # share of the respondent's DA in apartment buildings (H1d, H1e)
         pct_towers          = apartment_in_building_less_5_pct_da + apartment_in_building_plus_5_pct_da,
         # first- and second-order neighbouring DAs (H1e)
         higher_density_in1  = ifelse(pop_density_da_intersect1 > pop_density_da, 1, 0),
         higher_density_in2  = ifelse(pop_density_da_intersect2 > pop_density_da, 1, 0),
         # these are commented out in 6_Experiment.r, so its tower models only run if the variables already exist
         pct_towers_intersect1 = apartment_in_building_less_5_pct_da_intersect1 + apartment_in_building_plus_5_pct_da_intersect1,
         pct_towers_intersect2 = apartment_in_building_less_5_pct_da_intersect2 + apartment_in_building_plus_5_pct_da_intersect2,
         more_towers_in1     = ifelse(pct_towers_intersect1 > pct_towers, 1, 0),
         more_towers_in2     = ifelse(pct_towers_intersect2 > pct_towers, 1, 0))

#### Table 1: Demographics of the Experimental Groups ####

# One row per respondent, by treatment group; partisanship in the paper's order.
# Note: about 100 respondents missing age and gender all fall in Control (2_recodes.R assigns Control first);
# they drop out of the models, which control for age and gender
on22 %>%
  mutate(partisanship = factor(partisanship, levels = c("NDP", "Liberal", "Other", "PC"))) %>%
  select(age, male, income, Degree, partisanship, Experimental_Group) %>%
  tbl_summary(by    = Experimental_Group,
              label = list(age ~ "Age",
                           male ~ "Gender",
                           income ~ "Income",
                           Degree ~ "Degree Status",
                           partisanship ~ "Partisan Identity")) %>%
  as_gt() %>%
  gtsave("Tables/Descriptives.png")

#### Models ####

# OLS models: CR2 standard errors clustered by respondent, survey weights
fit_ols <- function(terms) {
  model <- lm_robust(reformulate(terms, response = "Development_Support"),
                     data     = on22_stacked,
                     se_type  = "CR2",
                     clusters = ResponseId,
                     weights  = weight)
  return(model)
}

# Mixed models: random intercepts for dissemination area and respondent, survey weights
fit_mixed <- function(terms) {
  model <- lmer(reformulate(c(terms, "(1 | DA2021)", "(1 | ResponseId)"), response = "Development_Support"),
                data    = on22_stacked,
                weights = weight)
  return(model)
}

mod_h1a          <- fit_ols(c(REG_VARS, CONTROLS, "partisanship"))
mod_h1b          <- fit_ols(c(REG_VARS, CONTROLS))
# identical to mod_h1b in 6_Experiment.r, so the H1b and H1c (OLS) columns match
mod_h1c          <- fit_ols(c(REG_VARS, CONTROLS))
mod_h1c_logit    <- glm(reformulate(c(REG_VARS, CONTROLS), response = "Support_development"),
                        data   = on22_stacked,
                        family = "binomial")
mod_h1d          <- fit_ols(c("Density*Development", REG_VARS[-2], CONTROLS))
mod_h1d_tower    <- fit_mixed(c("pct_towers*Development", REG_VARS[-2], CONTROLS))
mod_h1e_density1 <- fit_mixed(c("Development*higher_density_in1", "pop_density_da", "Experimental_Group", CONTROLS))
mod_h1e_density2 <- fit_mixed(c("Development*higher_density_in2", "pop_density_da", "Experimental_Group", CONTROLS))
mod_h1e_towers1  <- fit_mixed(c("Development*more_towers_in1", "pct_towers", "Experimental_Group", CONTROLS))
mod_h1e_towers2  <- fit_mixed(c("Development*more_towers_in2", "pct_towers", "Experimental_Group", CONTROLS))
mod_h1f_main     <- fit_ols(c("Renter", REG_VARS, CONTROLS))
mod_h1f_develop  <- fit_ols(c("Renter*Development", REG_VARS[-2], CONTROLS))
mod_h2a          <- fit_ols(c("partisanship*Experimental_Group", "Development", CONTROLS))
mod_h2a2         <- fit_ols(c("partisanship*Experimental_Group*Renter", "Development", CONTROLS))
mod_h2b          <- fit_ols(c("partisanship*Development", CONTROLS))

#### H1 by Development Type ####

# Treatment effects within each of the six development types, from a treatment x development interaction
mod_h1_by_type <- fit_ols(c("Experimental_Group*Development", CONTROLS))

H1_by_type <- avg_comparisons(mod_h1_by_type,
                              variables = "Experimental_Group",
                              by        = "Development")

H1_by_type

write_csv(as_tibble(H1_by_type), "Tables/cpp_study2_h1_by_development.csv")

#### Labels ####

# One set of labels for every table; the order here is the row order
DEVELOPMENTS <- c(semi_detached    = "Semi-Detached House",
                  condo_6_storey   = "6 Storey Condos",
                  rental_6_storey  = "6 Storey Rentals",
                  condo_15_storey  = "15 Storey Condos",
                  rental_15_storey = "15 Storey Rentals")
PARTIES      <- c(Liberal = "Liberal",
                  Other   = "Green/Other",
                  PC      = "PC")
TREATMENTS   <- c(Individual = "Individual Benefits",
                  Community  = "Community Benefits",
                  National   = "National Benefits")

coef_labels <- c("(Intercept)"         = "Intercept",
                 "partisanshipLiberal" = "Liberal Partisan (Ref. NDP)",
                 "partisanshipOther"   = "Green/Other",
                 "partisanshipPC"      = "PC Partisan",
                 "Experimental_GroupIndividual" = "Individual Benefits (Ref. Control)",
                 "Experimental_GroupCommunity"  = "Community Benefits",
                 "Experimental_GroupNational"   = "National Benefits")

# partisanship × treatment (H2a)
for (treatment in names(TREATMENTS)) {
  for (party in names(PARTIES)) {
    coef_labels[paste0("partisanship", party, ":Experimental_Group", treatment)] <- paste(PARTIES[party], "×", TREATMENTS[treatment])
  }
}

# renter and its interactions with partisanship and treatment (H1f, H2a2)
coef_labels["RenterRenter"] <- "Renter (Ref. Non-Renter)"
for (party in names(PARTIES)) {
  coef_labels[paste0("partisanship", party, ":RenterRenter")] <- paste(PARTIES[party], "× Renter")
}
for (treatment in names(TREATMENTS)) {
  coef_labels[paste0("Experimental_Group", treatment, ":RenterRenter")] <- paste("Renter ×", TREATMENTS[treatment])
}
for (treatment in names(TREATMENTS)) {
  for (party in names(PARTIES)) {
    coef_labels[paste0("partisanship", party, ":Experimental_Group", treatment, ":RenterRenter")] <- paste(PARTIES[party], "× Renter ×", TREATMENTS[treatment])
  }
}

# development type
coef_labels["Developmentsemi_detached"] <- "Semi-Detached House (Ref. Single Detached)"
for (development in names(DEVELOPMENTS)[-1]) {
  coef_labels[paste0("Development", development)] <- DEVELOPMENTS[development]
}

# development type × renter (H1f) and × partisanship (H2b)
for (development in names(DEVELOPMENTS)) {
  coef_labels[paste0("RenterRenter:Development", development)] <- paste("Renter ×", DEVELOPMENTS[development])
}
for (development in names(DEVELOPMENTS)) {
  for (party in names(PARTIES)) {
    coef_labels[paste0("partisanship", party, ":Development", development)] <- paste(PARTIES[party], "×", DEVELOPMENTS[development])
  }
}

# self-reported density (H1d)
coef_labels["DensitySuburban"] <- "Suburban (Ref. Urban)"
coef_labels["DensityRural"]    <- "Rural"
for (development in names(DEVELOPMENTS)) {
  coef_labels[paste0("DensitySuburban:Development", development)] <- paste("Suburban ×", DEVELOPMENTS[development])
  coef_labels[paste0("DensityRural:Development", development)]    <- paste("Rural ×", DEVELOPMENTS[development])
}

# share of towers in the respondent's DA (H1d, H1e)
coef_labels["pct_towers"] <- "% Towers in DA"
for (development in names(DEVELOPMENTS)) {
  coef_labels[paste0("pct_towers:Development", development)] <- paste("% Towers ×", DEVELOPMENTS[development])
}

# neighbouring DAs (H1e): first- and second-order share a row; the column says which
for (order in c("1", "2")) {
  coef_labels[paste0("higher_density_in", order)] <- "Neighbouring DA Denser"
  coef_labels[paste0("more_towers_in", order)]    <- "Neighbouring DA Has More Towers"
  for (development in names(DEVELOPMENTS)) {
    coef_labels[paste0("Development", development, ":higher_density_in", order)] <- paste("Neighbouring DA Denser ×", DEVELOPMENTS[development])
    coef_labels[paste0("Development", development, ":more_towers_in", order)]    <- paste("Neighbouring DA Has More Towers ×", DEVELOPMENTS[development])
  }
}

# controls
coef_labels <- c(coef_labels,
                 "age"             = "Age",
                 "maleMale"        = "Male",
                 "income"          = "Income",
                 "DegreeNo degree" = "No Degree")

# Goodness of fit: drop AIC, BIC, log-likelihood, F, RMSE and the standard-error row (covered in the notes)
GOF_MAP <- list(list(raw = "nobs",           clean = "N",              fmt = function(x) format(round(x), big.mark = ",")),
                list(raw = "r.squared",      clean = "R²",             fmt = 3),
                list(raw = "adj.r.squared",  clean = "Adj. R²",        fmt = 3),
                list(raw = "r2.marginal",    clean = "Marginal R²",    fmt = 3),
                list(raw = "r2.conditional", clean = "Conditional R²", fmt = 3),
                list(raw = "icc",            clean = "ICC",            fmt = 2))

NOTE_OLS   <- "OLS models are weighted, with CR2 standard errors clustered by respondent in parentheses."
NOTE_MIXED <- "Mixed models are weighted, with random intercepts for dissemination area (DA) and respondent."
NOTE_LOGIT <- "The logit (H1c) predicts rating a development above 5 on the 0-10 scale and is unweighted."
NOTE_H1E   <- "H1e models also control for the DA's population density (density models) or % towers (tower models)."
NOTE_PARTY <- "Models with partisanship exclude respondents with no party identification or lean."

#### Tables ####

TABLES <- list(
  list(caption = "Table A1: Model results for hypotheses H1a–H1d.",
       models  = list("H1a"                         = mod_h1a,
                      "H1b"                         = mod_h1b,
                      "H1c (OLS)"                   = mod_h1c,
                      "H1c (Logit)"                 = mod_h1c_logit,
                      "H1d (Self-Reported Density)" = mod_h1d,
                      "H1d (% Towers)"              = mod_h1d_tower),
       notes   = c(NOTE_OLS, NOTE_MIXED, NOTE_LOGIT, NOTE_PARTY),
       landscape = TRUE),
  list(caption = "Table A2: Model results for hypothesis H1e.",
       models  = list("Density, First-Order Neighbours"   = mod_h1e_density1,
                      "Density, Second-Order Neighbours"  = mod_h1e_density2,
                      "% Towers, First-Order Neighbours"  = mod_h1e_towers1,
                      "% Towers, Second-Order Neighbours" = mod_h1e_towers2),
       notes   = c(NOTE_MIXED, NOTE_H1E),
       landscape = FALSE),
  list(caption = "Table A3: Model results for support for development by homeownership status (H1f).",
       models  = list("Pooled"              = mod_h1f_main,
                      "By Development Type" = mod_h1f_develop),
       notes   = NOTE_OLS,
       landscape = FALSE),
  list(caption = "Table A4: Model results for hypotheses H2a–H2b.",
       models  = list("H2a"  = mod_h2a,
                      "H2a2" = mod_h2a2,
                      "H2b"  = mod_h2b),
       notes   = c(NOTE_OLS, NOTE_PARTY),
       landscape = FALSE))

# Times New Roman 9 pt, bold header, single-spaced rows, fitted to the page width
style_table <- function(table, width) {
  table <- table %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 9, part = "all") %>%
    bold(part = "header") %>%
    align(j = -1, align = "center", part = "all") %>%
    padding(padding.top = 0, padding.bottom = 0, part = "all") %>%
    line_spacing(space = 1, part = "all") %>%
    autofit() %>%
    fit_to_width(max_width = width)
  return(table)
}

#### Word Document ####

# One table per page; a landscape table gets its own section
write_tables <- function(tables, file) {
  doc <- read_docx()
  for (i in seq_along(tables)) {
    spec  <- tables[[i]]
    table <- modelsummary(spec$models,
                          output    = "flextable",
                          stars     = TRUE,
                          fmt       = 3,
                          coef_map  = coef_labels,
                          gof_map   = GOF_MAP,
                          notes     = spec$notes)
    table <- style_table(table, width = ifelse(spec$landscape, 9, 6.5))

    doc <- doc %>%
      body_add_fpar(fpar(ftext(spec$caption, fp_text(bold = TRUE, font.family = "Times New Roman", font.size = 11)))) %>%
      body_add_flextable(table)

    if (spec$landscape) {
      doc <- body_end_block_section(doc, block_section(prop_section(page_size = page_size(orient = "landscape"),
                                                                    type      = "nextPage")))
    } else if (i < length(tables)) {
      doc <- body_add_break(doc)
    }
  }
  print(doc, target = file)
  return(invisible(file))
}

write_tables(TABLES, OUTPUT_FILE)

#### Paper Tables: H1b, H2a and H2a2 ####

# The three models the paper reports, one table each
PAPER_TABLES <- list(
  list(caption = "Effect of benefit framing on support for development (H1b).",
       models  = list("H1b" = mod_h1b),
       notes   = NOTE_OLS,
       landscape = FALSE),
  list(caption = "Effect of benefit framing on support for development by partisanship (H2a).",
       models  = list("H2a" = mod_h2a),
       notes   = c(NOTE_OLS, NOTE_PARTY),
       landscape = FALSE),
  list(caption = "Effect of benefit framing on support for development by partisanship and renter status (H2a2).",
       models  = list("H2a2" = mod_h2a2),
       notes   = c(NOTE_OLS, NOTE_PARTY),
       landscape = FALSE))

write_tables(PAPER_TABLES, "Tables/cpp_study2_paper_tables.docx")

#### Paper Figures: H1b, H2a and H2a2 ####

# Treatment effects (each frame minus control) on the 0-1 support scale, with 95% CIs from the CR2 errors.
# The models are linear and the effects only vary by the grouping variables, so these equal the coefficients
TREATMENT_CONTRASTS <- c("Individual - Control" = "Individual Benefits",
                         "Community - Control"  = "Community Benefits",
                         "National - Control"   = "National Benefits")
PARTY_LABELS        <- c(NDP = "NDP", Liberal = "Liberal", Other = "Green/Other", PC = "PC")

effects_h1b  <- avg_comparisons(mod_h1b, variables = "Experimental_Group") %>%
  as.data.frame()
effects_h2a  <- avg_comparisons(mod_h2a, variables = "Experimental_Group", by = "partisanship") %>%
  as.data.frame()
effects_h2a2 <- avg_comparisons(mod_h2a2, variables = "Experimental_Group", by = c("partisanship", "Renter")) %>%
  as.data.frame()

effects_h1b <- effects_h1b %>%
  mutate(Treatment = factor(TREATMENT_CONTRASTS[contrast], levels = rev(TREATMENT_CONTRASTS)))
effects_h2a <- effects_h2a %>%
  mutate(Treatment    = factor(TREATMENT_CONTRASTS[contrast], levels = TREATMENT_CONTRASTS),
         partisanship = factor(partisanship, levels = rev(names(PARTY_LABELS))))
effects_h2a2 <- effects_h2a2 %>%
  mutate(Treatment    = factor(TREATMENT_CONTRASTS[contrast], levels = TREATMENT_CONTRASTS),
         partisanship = factor(partisanship, levels = rev(names(PARTY_LABELS))),
         Renter       = recode_values(Renter, "Renter" ~ "Renter", "Other" ~ "Non-Renter"))

bind_rows(effects_h1b %>% mutate(Model = "H1b"),
          effects_h2a %>% mutate(Model = "H2a"),
          effects_h2a2 %>% mutate(Model = "H2a2")) %>%
  select(Model, contrast, partisanship, Renter, estimate, std.error, conf.low, conf.high, p.value) %>%
  write_csv("Tables/cpp_study2_paper_effects.csv")

X_LABEL <- "Effect on Support for Development (0-1 Scale)"

h1b_plot <- effects_h1b %>%
  ggplot(aes(x = estimate, y = Treatment, xmin = conf.low, xmax = conf.high)) +
  geom_pointrange(colour = "darkblue", size = 0.6, linewidth = 1) +
  ref_vline() +
  labs(x = X_LABEL, y = NULL) +
  theme_custom() +
  theme(legend.position = "bottom")

save_plot("Plots/cpp_study2_h1b.png", h1b_plot, width = 6.5, height = 3)

h2a_plot <- effects_h2a %>%
  ggplot(aes(x = estimate, y = partisanship, xmin = conf.low, xmax = conf.high, colour = partisanship)) +
  facet_wrap(~Treatment, nrow = 1) +
  geom_pointrange(size = 0.6, linewidth = 1) +
  ref_vline() +
  scale_colour_party(guide = "none") +
  scale_y_discrete(labels = PARTY_LABELS) +
  labs(x = X_LABEL, y = NULL) +
  theme_custom() +
  theme(legend.position = "bottom",
        panel.spacing   = unit(1.5, "lines"))

save_plot("Plots/cpp_study2_h2a.png", h2a_plot, width = 9, height = 3.5)

h2a2_plot <- effects_h2a2 %>%
  ggplot(aes(x = estimate, y = partisanship, xmin = conf.low, xmax = conf.high,
             colour = partisanship, shape = Renter)) +
  facet_wrap(~Treatment, nrow = 1) +
  geom_pointrange(size = 0.6, linewidth = 1, position = position_dodge(width = 0.6)) +
  ref_vline() +
  scale_colour_party(guide = "none") +
  scale_y_discrete(labels = PARTY_LABELS) +
  labs(x = X_LABEL, y = NULL, shape = NULL) +
  theme_custom() +
  theme(legend.position = "bottom",
        panel.spacing   = unit(1.5, "lines"))

save_plot("Plots/cpp_study2_h2a2.png", h2a2_plot, width = 9, height = 4.5)
