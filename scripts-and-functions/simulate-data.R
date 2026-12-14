# Simulated data for the Stage 1 registered report.
#
# This script is a stand-in for real data: it simulates the Qualtrics export
# as it will arrive (raw tag names, one populated choice column per arm, T2
# opt-outs blank, education 7 = "Prefer not to say"), then renames and derives
# analysis variables exactly as we will for the real data. It mirrors the
# `simulate` and `derive` chunks of the old July PAP (git 783fb70), same seed.
#
# When real data arrive, replace this with a load-data.R that reads the export
# and applies the rename map in the PAP; everything downstream stays the same.
#
# Requires: dplyr. Produces: export_raw, df_raw, df (analytic sample).

set.seed(42)
N_raw <- 3750L
arms  <- c("Control", "T1", "T2", "T3", "T4")

# condition := randomizer assignment (a separate embedded-data field in the real export)
condition <- factor(sample(rep(arms, each = N_raw / 5)), levels = arms)

ResponseId <- sprintf("R_%08d", seq_len(N_raw))
QID2 <- 1L                                                       # consenters (non-consenters screened out)
Q11  <- ifelse(rbinom(N_raw, 1, 0.95) == 1L, 5L, sample(1:4, N_raw, TRUE))  # attn (5 = pass)
Q6   <- pmax(18L, pmin(80L, round(rnorm(N_raw, 38, 12))))        # age
Q7   <- sample(c("Male", "Female", "Non-binary", "Prefer Not to Say", "Prefer to self-identify"),
               N_raw, TRUE, prob = c(0.47, 0.47, 0.02, 0.02, 0.02))         # gender
Q8   <- sample(1:7, N_raw, TRUE, prob = c(0.03,0.18,0.22,0.10,0.27,0.18,0.02)) # education (7=PNTS)
Q1   <- sample(state.name, N_raw, TRUE)                          # state
diet_pool <- c("", "none", "no", "n/a", "no restrictions", "none that i know of",
               "vegetarian", "I am vegetarian", "veggie", "vegan", "I'm vegan",
               "plant-based / vegan", "pescatarian", "pescetarian - i eat fish",
               "flexitarian", "mostly plant based, flexitarian", "omnivore",
               "i eat everything", "no i eat meat", "lactose intolerant", "dairy allergy",
               "gluten free / celiac", "nut allergy", "allergic to peanuts",
               "halal", "kosher", "shellfish allergy")
Q10  <- sample(diet_pool, N_raw, TRUE)                           # dietary free text

# True uptake by arm: each ATE sits a few pp above its H1 threshold
# (thresholds 10/20/30/30 pp; true ATEs 13/24/36/34 pp)
p_veg      <- c(Control = 0.20, T1 = 0.33, T2 = 0.44, T3 = 0.56, T4 = 0.54)
veg_latent <- rbinom(N_raw, 1, p_veg[as.character(condition)])

# Per-arm choice columns AS EXPORTED: radio arms 1=Tofu,2=Chicken; T2 1=Tofu, BLANK=Chicken
Q13 <- ifelse(condition == "Control", 2L - veg_latent, NA_integer_)
Q15 <- ifelse(condition == "T1",      2L - veg_latent, NA_integer_)
Q17 <- ifelse(condition == "T2" & veg_latent == 1L, 1L, NA_integer_)
Q19 <- ifelse(condition == "T3",      2L - veg_latent, NA_integer_)
Q27 <- ifelse(condition == "T4",      2L - veg_latent, NA_integer_)

# Satisfaction (1-5); means chosen so dissatisfaction (<=2) runs ~8/13/21/15/16%,
# under every ceiling (20/30/20/20) and ordered per the exploratory expectation:
# Control < T1 < T3 <= T4 < T2
q21_mu <- c(Control = 3.9, T1 = 3.65, T2 = 3.3, T3 = 3.55, T4 = 3.5)
clamp15 <- function(mu) pmax(1L, pmin(5L, round(rnorm(N_raw, mu, 1))))
Q21 <- clamp15(q21_mu[as.character(condition)])                  # chosen meal (PRIMARY)
Q26 <- clamp15((q21_mu + 0.15)[as.character(condition)])         # available choices
Q24 <- clamp15(q21_mu[as.character(condition)])                  # presentation
Q22 <- pmax(0L, pmin(100L, round(rnorm(N_raw, 50, 20))))         # norms 0-100

# Manipulation check Q20: 1=Chicken, 2=Tofu; ~95% consistent with the recorded choice
Q20 <- ifelse(rbinom(N_raw, 1, 0.95) == 1L,
              ifelse(veg_latent == 1L, 2L, 1L),
              ifelse(veg_latent == 1L, 1L, 2L))

export_raw <- data.frame(ResponseId, QID2, Q11, Q6, Q7, Q8, Q1, Q10,
                         Q13, Q15, Q17, Q19, Q27, Q21, Q26, Q24, Q20, Q22,
                         condition, stringsAsFactors = FALSE)

# ---- Rename + derive analysis variables (matches the codebook) ----

df_raw <- export_raw |>
  rename(
    response_id      = ResponseId,
    consent          = QID2,
    attn_response    = Q11,
    age              = Q6,
    gender           = Q7,
    education_code   = Q8,
    state            = Q1,
    diet_text        = Q10,
    choice_control   = Q13,
    choice_t1        = Q15,
    choice_t2        = Q17,
    choice_t3        = Q19,
    choice_t4        = Q27,
    sat_chosen       = Q21,
    sat_choices      = Q26,
    sat_presentation = Q24,
    manip_code       = Q20,
    norms_estimate   = Q22
  )

ed_labels <- c("Less than high school", "High school diploma or GED", "Some college",
               "2 year degree", "4 year degree", "Graduate degree", "Prefer not to say")

df_raw <- df_raw |>
  mutate(
    attn_pass     = as.integer(attn_response == 5L),
    education     = factor(ed_labels[education_code], levels = ed_labels),
    education_num = ifelse(education_code == 7L, NA_integer_, education_code),
    # Behavioral: coalesce per-arm choices. Tofu=1, Chicken=0.
    # T2: box checked (==1) = Tofu; BLANK = opted out to Chicken = 0 (NOT missing).
    chose_veg = case_when(
      condition == "Control" ~ as.integer(choice_control == 1L),
      condition == "T1"      ~ as.integer(choice_t1 == 1L),
      condition == "T2"      ~ as.integer(!is.na(choice_t2) & choice_t2 == 1L),
      condition == "T3"      ~ as.integer(choice_t3 == 1L),
      condition == "T4"      ~ as.integer(choice_t4 == 1L)
    ),
    meal_chosen = factor(ifelse(chose_veg == 1L, "Tofu", "Chicken"),
                         levels = c("Chicken", "Tofu")),
    manip_meal  = factor(ifelse(manip_code == 2L, "Tofu", "Chicken"),
                         levels = c("Chicken", "Tofu")),
    manip_ok    = as.integer((manip_code == 2L & chose_veg == 1L) |
                             (manip_code == 1L & chose_veg == 0L)),
    dissat_chosen       = as.integer(sat_chosen       <= 2L),
    dissat_choices      = as.integer(sat_choices      <= 2L),
    dissat_presentation = as.integer(sat_presentation <= 2L)
  )

# Exclusion: failed attention check (applied before any analysis)
df <- filter(df_raw, attn_pass == 1L)
