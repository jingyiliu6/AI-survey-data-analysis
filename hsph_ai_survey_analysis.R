# =============================================================
# HSPH Generative AI Survey — Analysis & Visualization
# =============================================================
# Workflow:
#   1. Export TWO CSVs from Qualtrics (Data & Analysis > Export):
#        - "labels"  version (choice text)  -> readable plots
#        - "values"  version (numeric)      -> ordering Likert/scales
#      In export options choose "Download all fields" and
#      "Split multi-value fields into columns".
#   2. Put both CSVs in your working directory.
#   3. STEP 0 below prints all column names so you can confirm
#      which variable name maps to which question, then fill in
#      the `vars` list. Everything else runs off that mapping.
#
# Question types in this survey:
#   SINGLE-SELECT : degree program, department, frequency of use,
#                   how AI content is used, disclosure, proficiency(1-5),
#                   guidance sufficiency, agreement w/ policy
#   MULTI-SELECT  : AI tools used, academic tasks, course tasks,
#                   assignment types, verification methods, training,
#                   limitations aware of, acceptable uses, motivators,
#                   deterrents, policy types encountered, initiatives
#   OPEN-ENDED    : describe training, explain policy-agreement response,
#                   desired guidance/support, plus "Other (specify)" fields
# =============================================================

library(tidyverse)
library(scales)
# install.packages(c("likert","tidytext")) # if not installed

# =============================================================
# STEP 0 — LOAD DATA & INSPECT COLUMN NAMES
# =============================================================
# Qualtrics CSVs have 3 header rows: names / question text / ImportId

read_qualtrics <- function(path) {
  nm <- read_csv(path, n_max = 0, show_col_types = FALSE) |> names()
  dat <- read_csv(path, skip = 3, col_names = FALSE, show_col_types = FALSE)
  colnames(dat) <- nm
  dat
}

df_lab <- read_qualtrics("Survey Label.csv")   # choice text
df_val <- read_qualtrics("Survey value.csv")   # numeric codes

# Build a codebook (variable name <-> full question text from row 2)
qtext <- read_csv("Survey Label.csv", skip = 1, n_max = 1,
                  col_names = FALSE, show_col_types = FALSE)
codebook <- tibble(variable = names(df_lab),
                   question = as.character(qtext[1, ]))

# >>> RUN THIS and read the output to map questions to variables <<<
print(codebook, n = Inf)

# =============================================================
# STEP 1 — MAP YOUR VARIABLES  (EDIT THIS SECTION)
# =============================================================
# Fill in the actual column names from STEP 0. For multi-selects,
# Qualtrics creates one column per option (e.g., Q4_1, Q4_2 ...).
# Use a "starts_with" prefix to grab them all.

vars <- list(
  # --- single-select ---
  program       = "Q1",    # degree program
  department    = "Q2",    # department
  frequency     = "Q5",    # how frequently use gen AI
  ai_use_style  = "Q8",    # how AI content used in assessments
  disclosure    = "Q12",   # disclose to instructors
  proficiency   = "Q13",   # 1-5 self-rated proficiency
  guidance_suff = "Q24",   # how sufficient is guidance
  policy_agree  = "Q25",   # agreement with policies

  # --- multi-select prefixes (one column per option) ---
  tools         = "Q3",    # AI tools used
  acad_tasks    = "Q6",    # general academic tasks
  course_tasks  = "Q7",    # course-related tasks
  assign_types  = "Q9",    # assignment types
  verify        = "Q11",   # verification methods
  training      = "Q14",   # formal training received
  limitations   = "Q16",   # AI limitations aware of
  acceptable    = "Q18",   # acceptable uses
  motivators    = "Q19",   # reasons that motivate use
  deterrents    = "Q20",   # reasons less likely to use
  policy_types  = "Q23",   # policy types encountered
  initiatives   = "Q27",   # school initiatives would support

  # --- open-ended text ---
  training_desc = "Q15",   # describe training received
  policy_why    = "Q26",   # explain policy-agreement response
  desired_guid  = "Q28"    # desired guidance/support
)

# =============================================================
# STEP 2 — REUSABLE PLOTTING FUNCTIONS
# =============================================================

# --- 2a. Single-select bar chart (counts + %) ---
plot_single <- function(data, var, title = NULL, order_by_freq = TRUE) {
  d <- data |>
    filter(!is.na(.data[[var]]), .data[[var]] != "") |>
    count(level = .data[[var]]) |>
    mutate(pct = n / sum(n))
  if (order_by_freq) d <- d |> mutate(level = fct_reorder(level, n))
  ggplot(d, aes(level, n)) +
    geom_col(fill = "#A41034") +                       # Harvard crimson
    geom_text(aes(label = paste0(n, " (", percent(pct, accuracy = 1), ")")),
              hjust = -0.05, size = 3.2) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(title = title %||% var, x = NULL, y = "Respondents") +
    theme_minimal(base_size = 12)
}

# --- 2b. Multi-select bar chart (counts; % of respondents) ---
# Pass the prefix; grabs all columns starting with it.
# Works whether option columns hold the choice text or 1/NA.
plot_multi <- function(data, prefix, title = NULL) {
  cols <- names(data)[startsWith(names(data), prefix)]
  n_resp <- data |>                                    # denominator = anyone who answered the block
    filter(if_any(all_of(cols), ~ !is.na(.x) & .x != "")) |>
    nrow()
  d <- data |>
    select(all_of(cols)) |>
    pivot_longer(everything(), names_to = "col", values_to = "val") |>
    filter(!is.na(val), val != "") |>
    count(option = val, name = "n") |>
    mutate(pct = n / n_resp) |>
    arrange(desc(n))
  ggplot(d, aes(fct_reorder(option, n), n)) +
    geom_col(fill = "#1f6f8b") +
    geom_text(aes(label = paste0(n, " (", percent(pct, accuracy = 1), ")")),
              hjust = -0.05, size = 3.2) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
    labs(title = title %||% prefix, x = NULL,
         y = paste0("Respondents selecting (n = ", n_resp, " answered)")) +
    theme_minimal(base_size = 12)
}

# helper for default titles
`%||%` <- function(a, b) if (is.null(a)) b else a

# =============================================================
# STEP 3 — SINGLE-SELECT QUESTIONS
# =============================================================

plot_single(df_lab, vars$program,    "Degree program")
plot_single(df_lab, vars$department, "Department")
plot_single(df_lab, vars$ai_use_style,
            "How AI-generated content is used in assignments")
plot_single(df_lab, vars$disclosure, "Disclosure of AI use to instructors")
plot_single(df_lab, vars$guidance_suff,
            "Perceived sufficiency of Chan School AI guidance")

# Frequency of use — keep logical order rather than by-frequency
freq_levels <- c("Multiple times per day","About once per day",
                 "A few times per week","About once per week",
                 "Rarely or never")
df_lab |>
  filter(!is.na(.data[[vars$frequency]])) |>
  mutate(f = factor(.data[[vars$frequency]], levels = freq_levels)) |>
  count(f) |> mutate(pct = n/sum(n)) |>
  ggplot(aes(f, n)) +
  geom_col(fill = "#A41034") +
  geom_text(aes(label = percent(pct, accuracy = 1)), vjust = -0.4, size = 3.2) +
  labs(title = "Frequency of generative AI use for school work",
       x = NULL, y = "Respondents") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

# =============================================================
# STEP 4 — PROFICIENCY (1–5 scale): use VALUES file for ordering
# =============================================================
prof_labels <- c("1 - Beginner","2","3","4","5 - Expert")
df_val |>
  filter(!is.na(.data[[vars$proficiency]])) |>
  mutate(p = factor(.data[[vars$proficiency]], levels = 1:5, labels = prof_labels)) |>
  count(p) |> mutate(pct = n/sum(n)) |>
  ggplot(aes(p, n)) +
  geom_col(fill = "#3c6e47") +
  geom_text(aes(label = percent(pct, accuracy = 1)), vjust = -0.4, size = 3.2) +
  labs(title = "Self-rated proficiency with generative AI",
       subtitle = paste0("Mean = ",
         round(mean(df_val[[vars$proficiency]], na.rm = TRUE), 2)),
       x = NULL, y = "Respondents") +
  theme_minimal(base_size = 12)

# =============================================================
# STEP 5 — POLICY AGREEMENT (Likert): diverging stacked bar
# =============================================================
# Note: this item has a "Varies too much across courses" escape option.
# Separate it out, then plot the ordered agreement levels.
agree_levels <- c("Completely disagree","Somewhat disagree","Neutral",
                  "Somewhat agree","Completely agree")

policy_clean <- df_lab |>
  filter(!is.na(.data[[vars$policy_agree]])) |>
  mutate(resp = .data[[vars$policy_agree]])

# how many chose the "varies" escape
policy_clean |> count(resp) |> arrange(desc(n)) |> print()

policy_clean |>
  filter(resp %in% agree_levels) |>
  mutate(resp = factor(resp, levels = agree_levels)) |>
  count(resp) |> mutate(pct = n/sum(n)) |>
  ggplot(aes(resp, pct, fill = resp)) +
  geom_col() +
  scale_fill_brewer(palette = "RdYlGn") +
  scale_y_continuous(labels = percent) +
  labs(title = "Agreement with AI policies encountered",
       x = NULL, y = "Percent", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1),
        legend.position = "none")

# =============================================================
# STEP 6 — MULTI-SELECT QUESTIONS
# =============================================================
plot_multi(df_lab, vars$tools,        "Generative AI tools used")
plot_multi(df_lab, vars$acad_tasks,   "General academic tasks AI used for")
plot_multi(df_lab, vars$course_tasks, "Course-related tasks AI used for")
plot_multi(df_lab, vars$assign_types, "Assignment types AI used for")
plot_multi(df_lab, vars$verify,       "How AI information is verified")
plot_multi(df_lab, vars$training,     "Formal AI training received")
plot_multi(df_lab, vars$limitations,  "AI limitations respondents are aware of")
plot_multi(df_lab, vars$acceptable,   "Uses considered acceptable")
plot_multi(df_lab, vars$motivators,   "Reasons that motivate AI use")
plot_multi(df_lab, vars$deterrents,   "Reasons that deter AI use")
plot_multi(df_lab, vars$policy_types, "AI policy types encountered")
plot_multi(df_lab, vars$initiatives,  "School AI initiatives supported")

# =============================================================
# STEP 7 — OPEN-ENDED TEXT QUESTIONS
# =============================================================
# (a) clean list of responses for reading / manual thematic coding
# (b) optional quick word-frequency to spot common themes

summarize_text <- function(data, var, out_csv = NULL) {
  d <- data |>
    select(resp = all_of(var)) |>
    filter(!is.na(resp), str_trim(resp) != "")
  cat("\n----", var, "----  (", nrow(d), "responses )\n")
  print(d, n = Inf)
  if (!is.null(out_csv)) write_csv(d, out_csv)
  invisible(d)
}

txt_train  <- summarize_text(df_lab, vars$training_desc, "text_training.csv")
txt_policy <- summarize_text(df_lab, vars$policy_why,    "text_policy_reason.csv")
txt_guid   <- summarize_text(df_lab, vars$desired_guid,  "text_desired_guidance.csv")

# Optional: word-frequency chart for the richest open-ended question
library(tidytext)
txt_guid |>
  unnest_tokens(word, resp) |>
  anti_join(stop_words, by = "word") |>
  filter(!word %in% c("ai","chan","school","use","using")) |>  # drop ubiquitous terms
  count(word, sort = TRUE) |>
  slice_head(n = 20) |>
  ggplot(aes(fct_reorder(word, n), n)) +
  geom_col(fill = "#3c6e47") +
  coord_flip() +
  labs(title = "Common words: desired AI guidance/support",
       x = NULL, y = "Frequency") +
  theme_minimal(base_size = 12)

# =============================================================
# STEP 8 — CROSS-TABS (optional): e.g., proficiency by program
# =============================================================
df_lab |>
  bind_cols(prof = df_val[[vars$proficiency]]) |>
  filter(!is.na(.data[[vars$program]]), !is.na(prof)) |>
  group_by(program = .data[[vars$program]]) |>
  summarise(mean_prof = mean(prof, na.rm = TRUE), n = n(), .groups = "drop") |>
  filter(n >= 5) |>                                  # suppress tiny groups
  ggplot(aes(fct_reorder(program, mean_prof), mean_prof)) +
  geom_col(fill = "#A41034") +
  geom_text(aes(label = round(mean_prof, 2)), hjust = -0.1, size = 3.2) +
  coord_flip() +
  labs(title = "Mean self-rated proficiency by program (n >= 5)",
       x = NULL, y = "Mean proficiency (1-5)") +
  theme_minimal(base_size = 12)

# =============================================================
# STEP 9 — SAVE ALL PLOTS (optional)
# =============================================================
# Wrap any plot in ggsave, e.g.:
# p <- plot_multi(df_lab, vars$tools, "Generative AI tools used")
# ggsave("fig_tools.png", p, width = 8, height = 5, dpi = 300)
