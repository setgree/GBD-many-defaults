# Codebook — Plant-Based Food Defaults (GBD–Stanford)

Analytic dataset: one row per consenting respondent who finished the survey (N ~ 3,750). A robustness check repeats H1 and H2 on those who passed the attention check. Variables are named for legibility; the **source item** column maps each back to the Qualtrics survey, and **derived** variables list how they are constructed. `scripts-and-functions/load-survey-data.R` builds these variables from the export. Primary outcomes are `chose_veg` (H1) and `sat_chosen` / `dissat_chosen` (H2).

| variable | label | type | values / coding | source item | notes |
| --- | --- | --- | --- | --- | --- |
| response_id | Respondent ID | string | Random string (e.g. R_GkF3gustY3pXXGl) | ResponseId | Unique per response. In shared data, Qualtrics' original ResponseId is replaced with a random string so it cannot be traced back to the survey owner's identified record. |
| condition | Experimental condition | factor | Control, T1, T2, T3, T4 | Randomizer field | Read from the survey-flow randomizer, NOT inferred from the choice columns (a T2 opt-out blanks every choice column). |
| consent | Consented to participate | integer 0/1 | 1 = agreed | consent (explicit export tag, 2026-07-06 QSF) | Non-consenters are screened out, so analytic data are all 1; retained for the CONSORT flow count. |
| attn_response | Attention-check response | integer 1-5 | 1 = Strongly agree ... 5 = Strongly disagree | attn_response (explicit export tag, 2026-07-06 QSF) | Instructed-response item: 'Please select strongly disagree.' |
| attn_pass | Passed attention check | integer 0/1 | 1 = answered 'Strongly disagree' (attn_response == 5) | derived from attn_response | Not an exclusion; defines the robustness-check sample for H1 and H2. |
| age | Age (years) | integer | 18-80+ (open numeric entry) | Q6 | Self-reported. |
| gender | Gender | factor | Male, Female, Non-binary, Prefer Not to Say, Prefer to self-identify | Q7 | 'Prefer to self-identify' has an associated free-text field not retained here. |
| education | Highest education completed | factor (ordered 1-6, plus PNTS) | 1 Less than high school; 2 High school/GED; 3 Some college; 4 2-year degree; 5 4-year degree; 6 Graduate degree; Prefer not to say | Q8 | Note: 'Prefer not to say' is a NON-RESPONSE, not a higher level than 6. |
| education_num | Education, numeric | integer 1-6, NA | 1-6 as above; NA if 'Prefer not to say' | derived from education | Use this (not the raw code) as a numeric covariate so PNTS is not treated as the top of the scale. |
| state | US state of residence | factor | 50 states + DC + PR; 'I do not reside in the United States' | Q1 | Descriptive only. |
| diet_any | Reports a dietary restriction or allergy | integer 0/1 | 1 = 'Yes (Please specify)'; 0 = 'No' | Q10 | Optional item; Yes/No since the October 2026 instrument. |
| diet_text | Dietary restrictions/allergies (free text) | string | Open text, optional; may be blank | Q10_1_TEXT | Verbatim response; the text box attached to Q10's 'Yes' option (a standalone text item, tagged Q10, before October 2026). |
| diet_cat | Dietary category (coded) | factor | Vegan; Vegetarian; Pescatarian; Flexitarian; Omnivore (stated); Allergy/intolerance only; Halal; Kosher; None stated; Other/uncoded | derived from diet_text | EXPLORATORY. Case-insensitive regex coding; finalized after inspecting real responses. |
| meal_chosen | Meal chosen | factor | Tofu, Chicken | derived from per-arm choice items (Q13/Q15/Q17/Q19/Q27) | Coalesced across arms. In T2 (opt-out checkbox, exports as plain Q17 (verified vs. test export 2026-07-06)), a BLANK response = Chicken (opted out), not missing. |
| chose_veg | Chose plant-based meal | integer 0/1 | 1 = Tofu (plant-based); 0 = Chicken | derived from meal_chosen | PRIMARY BEHAVIORAL OUTCOME (H1). |
| sat_chosen | Satisfaction with meal chosen | integer 1-5 | 1 = Extremely dissatisfied ... 5 = Extremely satisfied | Q21 | PRIMARY REACTANCE OUTCOME (H2). |
| dissat_chosen | Dissatisfied with meal chosen | integer 0/1 | 1 = sat_chosen <= 2 (Somewhat or Extremely dissatisfied) | derived from sat_chosen | H2 is evaluated on this indicator vs. per-arm ceilings. |
| sat_choices | Satisfaction with available choices | integer 1-5 | 1 = Extremely dissatisfied ... 5 = Extremely satisfied | Q26 | Secondary reactance. |
| dissat_choices | Dissatisfied with available choices | integer 0/1 | 1 = sat_choices <= 2 | derived from sat_choices | Secondary. |
| sat_presentation | Satisfaction with how choices were presented | integer 1-5 | 1 = Extremely dissatisfied ... 5 = Extremely satisfied | Q24 | Secondary reactance. If the survey collects Prolific IDs and that item is also tagged Q24, deidentify-prolific-exports.R drops it by its question text, leaving this one. |
| dissat_presentation | Dissatisfied with presentation | integer 0/1 | 1 = sat_presentation <= 2 | derived from sat_presentation | Secondary. |
| manip_meal | Manipulation check: reported meal ordered | factor | Chicken, Tofu | Q20 | Note: in the raw survey export Q20 is coded 1=Chicken, 2=Tofu (reverse of chose_veg). |
| manip_ok | Manipulation check passed | integer 0/1 | 1 = reported meal matches recorded choice | derived from manip_meal and meal_chosen | Secondary; reported by condition. |
| norms_estimate | Perceived % choosing the same meal | integer 0-100 | 0-100 slider | Q22_1 (slider exports one column per statement) | Descriptive norms; secondary. |
| free_text | Anything else to tell us (free text) | string | Open text, optional; may be blank | Q25 | EXPLORATORY; qualitative summary only. |

## Coding conventions

- **Satisfaction items** (`sat_*`): 1 = Extremely dissatisfied, 2 = Somewhat dissatisfied, 3 = Neither, 4 = Somewhat satisfied, 5 = Extremely satisfied. The `dissat_*` indicators are 1 when the item is <= 2.
- **`chose_veg`**: 1 = Tofu (plant-based), 0 = Chicken. Built by coalescing the five per-arm choice items. In T2 (single opt-out checkbox) a **blank response is a Chicken choice (0), not missing** — the participant unchecked the pre-checked Tofu box to opt out.
- **`condition`** is taken from the survey-flow randomizer. It cannot be recovered from the choice columns alone, because a T2 opt-out leaves all of them blank.
- **`education_num`** sets 'Prefer not to say' to NA so it is not treated as the highest education level.
- **Export format.** Qualtrics may export choice text rather than numeric codes; load-survey-data.R maps each label to its QSF choice ID, so the numeric codings above hold either way.
- **Identifiers.** Raw exports carry Prolific IDs and live in `data/private/`, which is gitignored. `scripts-and-functions/deidentify-prolific-exports.R` writes the shared copies in `data/`: no Prolific IDs, random response IDs, timestamps cut to the date, rows shuffled, and responses from participants who returned the study or revoked consent dropped. The Prolific export also loses Total approvals and Completion code.
- **Exploratory** variables (`diet_cat`, `free_text`): no inferential claims; `diet_cat` regex coding is provisional and will be finalized after inspecting real responses.
