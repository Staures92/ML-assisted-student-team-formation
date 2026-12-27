# 0. PACKAGES, SEED, OUTPUT FOLDERS

pkgs <- c("ggplot2", "rpart", "rpart.plot", "randomForest", "factoextra", "cluster")

to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install) > 0) install.packages(to_install, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

SEED <- 20
set.seed(SEED)
 
dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)



# Every number for the memo goes to the console AND to results/memo_numbers.txt
NUM_FILE <- "results/memo_numbers.txt"
if (file.exists(NUM_FILE)) invisible(file.remove(NUM_FILE))
say <- function(...) {
  txt <- paste0(...)
  cat(txt, "\n")
  cat(txt, "\n", file = NUM_FILE, append = TRUE)
}
say_table <- function(x, title) {
  say("\n--- ", title, " ---")
  out <- capture.output(print(x))
  for (l in out) say(l)
}
save_plot <- function(p, file, w = 7, h = 4.5) {
  ggsave(file.path("figures", file), p, width = w, height = h, dpi = 150)
}

skill_cols <- c("skill_prog", "skill_ml", "skill_stats", "skill_fin",
                "skill_esg", "skill_viz", "skill_comm")


#====================================================================================================================
# DATA:- OPTION B (Actual student data is not available, so we simulate a realistic dataset.)
#
# ASSUMPTIONS:
#
# A1  Class size. 44 students answer the form. The export has 45 rows because one student submitted twice.
#
# A2  Backgrounds of a sustainable-finance master's class, taken as fixed numbers (as on an enrolment list):
#       Finance/Economics 15, Business/Management 9,
#       Maths/Statistics 7, CS/Engineering 6,
#       Environmental/Social science 7.
#
# A3  Each student has three hidden abilities: Technical (T),
#     Domain (D = finance/ESG knowledge) and Communication (C).
#     People specialise: each student has a "home strength"
#     (quant, domain or communication) that lifts one ability.
#     Background decides how likely each home strength is
#     (e.g. CS: 75% quant; Finance: 60% domain; Business: 50% comm).
#     Background also shifts the abilities a little on top.
#     Outside the home strength, abilities vary freely and are only
#     weakly correlated (T-D +0.1, T-C -0.1, D-C +0.2): coders CAN present.
#
# A4  Self-confidence. Every student has a personal "confidence" shift
#     added to ALL their ratings (some people rate everything high,
#     some everything low). This is why real self-ratings are all
#     positively correlated with each other.
#
# A5  Skills that move together:
#       prog  <- T
#       ml    <- T, but lower than prog (you code before you model)
#       stats <- mostly T, partly D (economists also do statistics)
#       fin   <- D (lower for environmental-science students)
#       esg   <- partly D, plus a big boost for environmental students
#       viz   <- 30% T, 70% C (visualising is coding AND storytelling)
#       comm  <- C
#     plus individual noise on every skill.
#
# A6  Turning abilities into 1-5 answers: 5 is rarer than 4 (modesty),
#     and about 30% of people who "should" answer 3 avoid the middle
#     and answer 2 or 4. Self-ratings therefore pile up at 2 and 4.
#
# A7  Who chooses which role (4 options): Coder, Finance/ESG analyst,
#     Presenter, Project lead. Students mostly choose the area where
#     they are RELATIVELY strongest, with noise (random-utility model).
#     "Project lead" is rare (~10%) and only weakly linked to skills:
#     people choose it for reasons the form does not measure.
#     The role depends on the TRUE abilities, while the model only sees
#     the noisy SELF-RATINGS, so the role cannot be predicted perfectly.
#
# A8  Topic depends loosely on background (environmental -> nature and
#     climate risk; finance -> green bonds and ESG ratings; etc).
#
# A9  Imperfections that a real export has:
#       - one duplicate respondent
#       - 5 missing answers, more often on skill_ml and skill_esg
#         (the hardest skills to judge yourself on)
#       - one who answered 5 to everything
#==================================================================================================================

make_raw_form <- function(seed = SEED, n = 44) {
  set.seed(seed)

  # A2 backgrounds 
  bg_levels <- c("Finance/Economics", "Business/Management",
                 "Maths/Statistics", "CS/Engineering",
                 "Environmental/Social science")
  background <- sample(rep(bg_levels, times = c(15, 9, 7, 6, 7)))

  # A3 hidden abilities 
  home_prob <- rbind(                 # quant domain comm
    "Finance/Economics"            = c(0.25, 0.60, 0.15),
    "Business/Management"          = c(0.10, 0.40, 0.50),
    "Maths/Statistics"             = c(0.70, 0.15, 0.15),
    "CS/Engineering"               = c(0.75, 0.05, 0.20),
    "Environmental/Social science" = c(0.10, 0.50, 0.40))
  home <- vapply(background, function(b) sample(1:3, 1, prob = home_prob[b, ]),
                 integer(1), USE.NAMES = FALSE)
  shift <- rbind(                     #   T     D     C
    "Finance/Economics"            = c( 0.0,  0.3,  0.0),
    "Business/Management"          = c(-0.3,  0.0,  0.3),
    "Maths/Statistics"             = c( 0.3,  0.0, -0.2),
    "CS/Engineering"               = c( 0.4, -0.3, -0.1),
    "Environmental/Social science" = c(-0.3,  0.2,  0.1))
  Sigma <- matrix(c( 1.0, 0.1, -0.1,
                     0.1, 1.0,  0.2,
                    -0.1, 0.2,  1.0), 3, byrow = TRUE)
  Z <- 0.55 * matrix(rnorm(n * 3), n) %*% chol(Sigma)
  A <- Z + shift[background, ] - 0.45
  boost <- c(1.4, 1.4, 1.7)[home]   # communicators are more visibly specialised
  A[cbind(seq_len(n), home)] <- A[cbind(seq_len(n), home)] + boost
  colnames(A) <- c("T", "D", "C")

  # A4 self-confidence 
  conf <- rnorm(n, 0.1, 0.25)

  # A5 skills that move together 
  env <- background == "Environmental/Social science"
  fin <- background == "Finance/Economics"
  e   <- function() rnorm(n, 0, 0.40)
  latent <- data.frame(
    skill_prog  = 1.00 * A[, "T"]                         + conf + e(),
    skill_ml    = 0.85 * A[, "T"] - 0.45                  + conf + e(),
    skill_stats = 0.60 * A[, "T"] + 0.30 * A[, "D"]       + conf + e(),
    skill_fin   = 1.00 * A[, "D"] - 0.6 * env             + conf + e(),
    skill_esg   = 0.60 * A[, "D"] + 0.9 * env - 0.2 * !(env | fin) + conf + e(),
    skill_viz   = 0.30 * A[, "T"] + 0.70 * A[, "C"]       + conf + e(),
    skill_comm  = 1.00 * A[, "C"]                         + conf + e())

  # A6 from ability to a 1-5 answer 
  to_likert <- function(x) {
    r   <- as.integer(cut(x, c(-Inf, -1.3, -0.45, 0.35, 1.25, Inf)))
    mid <- r == 3 & runif(length(r)) < 0.30          # avoid the middle
    r[mid] <- ifelse(x[mid] < -0.05, 2L, 4L)
    r
  }
  skills <- as.data.frame(lapply(latent, to_likert))
  

  # A7 preferred role (random-utility model)
  zs <- scale(A)
  gumbel <- -log(-log(matrix(runif(n * 4), n)))
  util <- cbind(
    1.6 * zs[, "T"] - 0.3 * zs[, "C"],                    # Coder
    1.4 * zs[, "D"],                                      # Finance/ESG analyst
    1.5 * zs[, "C"] - 0.3 * zs[, "T"],                    # Presenter
    -0.6 + 0.4 * zs[, "C"] + 0.3 * zs[, "D"]) +           # Project lead
    0.9 * gumbel
  roles <- c("Coder", "Finance/ESG analyst", "Presenter", "Project lead")
  pref_role <- roles[max.col(util)]

  # A8 topic 
  topics <- c("Climate risk", "Green bonds", "ESG ratings",
              "Impact investing", "Nature & biodiversity")
  topic_prob <- list(
    "Finance/Economics"            = c(.25, .30, .25, .15, .05),
    "Business/Management"          = c(.15, .20, .25, .35, .05),
    "Maths/Statistics"             = c(.40, .20, .30, .05, .05),
    "CS/Engineering"               = c(.40, .15, .30, .10, .05),
    "Environmental/Social science" = c(.30, .05, .10, .15, .40))
  topic <- vapply(background, function(b) sample(topics, 1, prob = topic_prob[[b]]),
                  character(1), USE.NAMES = FALSE)

  #  free text (not used in models) 
  powers <- c("I never miss a deadline", "Excel wizard", "Can explain anything to my grandmother",
              "Debugging at 2 am", "Making slides look good", "Reading annual reports for fun",
              "Calm under pressure", "Asking the awkward question", "Python, mostly",
              "Knowing the EU Taxonomy by heart", "Coffee", "Organising people",
              "Finding the right dataset", "Public speaking", "Writing clearly", "")
  superpower <- sample(powers, n, replace = TRUE)

  # names and timestamps (fictional; removed in Step 1)
  first <- c("Alex", "Maria", "Jonas", "Aisha", "Luca", "Ieva", "Tom", "Sofia", "Daniel",
             "Ruta", "Omar", "Elena", "Mantas", "Chloe", "Ivan", "Grace", "Paulo", "Nora",
             "Lukas", "Amara", "Emil", "Hana", "Marco", "Zoe", "Tadas", "Lea", "Kofi")
  last  <- c("Petraitis", "Novak", "Rossi", "Mensah", "Garcia", "Kazlauskas", "Muller",
             "Dubois", "Silva", "Nowak", "Haddad", "Jensen", "Ivanova", "Okafor", "Berg",
             "Laurent", "Vaitkus", "Costa", "Ahmed", "Fischer")
  all_names <- as.vector(outer(first, last, paste))
  full_name <- sample(all_names, n)
  timestamp <- as.POSIXct("2026-10-18 18:00:00", tz = "Europe/Vilnius") +
               sort(runif(n, 0, 40 * 3600))

  raw <- data.frame(timestamp, full_name, background, skills,
                    pref_role, topic, superpower, stringsAsFactors = FALSE)

  # A9 imperfections 
  # (a) the straight-liner: answered 5 to every skill
  sl <- sample(n, 1)
  raw[sl, skill_cols] <- 5L
  # (b) 5 missing answers, harder skills skipped more often
  candidates <- setdiff(seq_len(n), sl)
  na_rows <- sample(candidates, 5)
  na_cols <- sample(skill_cols, 5, replace = TRUE,
                    prob = c(.10, .25, .15, .10, .25, .10, .05))
  for (i in 1:5) raw[na_rows[i], na_cols[i]] <- NA
  # (c) duplicate: same person resubmits 15 min later, changes one answer
  d <- sample(setdiff(candidates, na_rows), 1)
  dup <- raw[d, ]
  dup$timestamp <- dup$timestamp + 15 * 60
  dup$skill_viz <- pmin(5L, dup$skill_viz + 1L)
  raw <- rbind(raw, dup)
  raw <- raw[order(raw$timestamp), ]
  rownames(raw) <- NULL
  raw
}

raw_form <- make_raw_form(SEED)



say("\n=== STEP 1: Question : which students have similar profiles, and can we see it? ===")

#   Theory   : a dictionary from business language to column names;
#              composite scores like ESG = E + S + G
#   Pitfall  : the first column is a real name, we first anonymise.

# Replace names by random anonymous IDs 
set.seed(SEED)
people <- unique(raw_form$full_name)
id_map <- setNames(sprintf("S%02d", sample(length(people))), people)
raw_form$student_id <- unname(id_map[raw_form$full_name])
raw_form$full_name  <- NULL          # names never leave this point
rm(id_map, people)

dat_out <- raw_form[, c("student_id", "timestamp", "background", skill_cols,
                        "pref_role", "topic", "superpower")]
dat_out$timestamp <- format(dat_out$timestamp, "%Y-%m-%d %H:%M:%S")
write.csv(dat_out, "team_game_data.csv", row.names = FALSE)

# reads the CSV
dat <- read.csv("team_game_data.csv", stringsAsFactors = FALSE)

# Dictionary 
dictionary <- data.frame(
  business = c("Who is the student", "Where they come from", "Can they handle data",
               "Can they model", "Can they test a hypothesis", "Do they know markets",
               "Do they know sustainability", "Can they show results",
               "Can they tell the story", "What they want to do",
               "What they want to work on", "Free text"),
  column   = c("student_id", "background", skill_cols, "pref_role", "topic", "superpower"),
  type     = c("ID (character)", "nominal factor", rep("ordinal 1-5, used as numeric", 7),
               "nominal factor (target)", "nominal factor", "text "))
write.csv(dictionary, "results/dictionary.csv", row.names = FALSE)
say_table(dictionary, "Step 1: dictionary")

#  Data quality: the three imperfections 
say("\n=== DATA QUALITY ===")
say("Rows in export: ", nrow(dat), " | unique students: ", length(unique(dat$student_id)))

# (a) duplicate respondent: keep the LATEST submission
dup_ids <- unique(dat$student_id[duplicated(dat$student_id)])
say("Duplicated respondent(s): ", paste(dup_ids, collapse = ", "),
    " -> keep the latest submission")
dat <- dat[order(dat$timestamp), ]
dat <- dat[!duplicated(dat$student_id, fromLast = TRUE), ]

# (b) missing values
na_count <- colSums(is.na(dat[skill_cols]))
say_table(na_count[na_count > 0], "Missing answers per skill")
na_ids <- dat$student_id[!complete.cases(dat[skill_cols])]
say("Students with a missing answer: ", paste(na_ids, collapse = ", "),
    " -> filled with the column median (rounded); too few rows to drop them")
# replaces missing values with the rounded column median
for (s in skill_cols) {
  med <- round(median(dat[[s]], na.rm = TRUE))
  dat[[s]][is.na(dat[[s]])] <- med
} 

# (c) straight-liner: answered 5 to everything
straight <- dat$student_id[apply(dat[skill_cols], 1, function(r) all(r == 5))]
say("Straight-liner(s) (5 to everything): ", paste(straight, collapse = ", "),
    " -> kept in the team list, excluded from the models (gives no information on profile)")

#  Types (Step 3 asks to declare them)
dat$background <- factor(dat$background)
dat$pref_role  <- factor(dat$pref_role)
dat$topic      <- factor(dat$topic)
# Skills: ordinal by nature, treated as numeric because the 5 levels are
# equally spaced labels and we need sums (composites) and distances (k-means).

# Composite scores and ratio (same idea as ESG = E + S + G) 
add_scores <- function(d) {
  # SUMS, as defined in the assignment (not means)
  d$tech_score   <- d$skill_prog + d$skill_ml + d$skill_stats   # 3 to 15
  d$domain_score <- d$skill_fin + d$skill_esg                   # 2 to 10
  d$comm_score   <- d$skill_viz + d$skill_comm                  # 2 to 10
  d$total_score  <- d$tech_score + d$domain_score + d$comm_score
  d$tech_ratio   <- round(d$tech_score / d$total_score, 3)
  d
}
dat <- add_scores(dat)

# Modelling set: everyone except the straight-liner
mod <- dat[!dat$student_id %in% straight, ]
mod$pref_role <- droplevels(mod$pref_role)
say("Students in the modelling set: ", nrow(mod))

# Memo question: "strongest student" vs "who should be our coder"
# Everyone tied with 5th place is kept, so ties are never cut arbitrarily.
rank_cols <- c("student_id", "total_score", "tech_score", "tech_ratio")
top_with_ties <- function(d, col, n = 5) {
  d <- d[order(-d[[col]], -d$tech_ratio), ]
  d[d[[col]] >= d[[col]][n], rank_cols]
}
top_total <- top_with_ties(mod, "total_score")
top_tech  <- top_with_ties(mod, "tech_score")
say_table(top_total, "Top 5 by total_score, ties included (the teacher's 'strongest student')")
say_table(top_tech,  "Top 5 by tech_score, ties included (the team's 'who should code')")
both <- intersect(top_tech$student_id, top_total$student_id)
say("Top coders who are also in the total_score list: ", length(both), " of ", nrow(top_tech),
    " (", paste(both, collapse = ", "), ")")


# Checks whether the resulting distribution supports assumption 6.
say_table(table(unlist(dat[skill_cols])), "All skill answers pooled (1-5)")


say("\n=== STEP 2: REPRODUCIBILITY ===")
same_data <- identical(make_raw_form(SEED), make_raw_form(SEED))
set.seed(SEED); km_a <- kmeans(scale(mod[skill_cols]), 3, nstart = 25)
set.seed(SEED); km_b <- kmeans(scale(mod[skill_cols]), 3, nstart = 25)
say("Generating the data twice with seed ", SEED, " gives identical data: ", same_data)
say("Running k-means twice with the seed gives identical clusters: ",
    identical(km_a$cluster, km_b$cluster))


say("\n=== STEP 3: DISTRIBUTIONS ===")

long <- stack(mod[skill_cols])
p_hist <- ggplot(long, aes(values)) +
  geom_histogram(binwidth = 1, boundary = 0.5, fill = "#02586a", colour = "white") +
  facet_wrap(~ind, ncol = 4) +
  scale_x_continuous(breaks = 1:5) +
  labs(title = "Self-rated skills (1-5)", x = "Rating", y = "Students") +
  theme_minimal()
save_plot(p_hist, "fig1_skill_histograms.png", 8, 4.5)

# Mean minus median is not enough to call a shape, so report the moment
# skewness and the share of answers at each end, and look at the histogram.
skewness <- function(x) mean((x - mean(x))^3) / mean((x - mean(x))^2)^1.5
desc <- data.frame(
  mean     = round(sapply(mod[skill_cols], mean), 2),
  median   = sapply(mod[skill_cols], median),
  skewness = round(sapply(mod[skill_cols], skewness), 2),
  n_low_1_2  = sapply(mod[skill_cols], function(x) sum(x <= 2)),
  n_mid_3    = sapply(mod[skill_cols], function(x) sum(x == 3)),
  n_high_4_5 = sapply(mod[skill_cols], function(x) sum(x >= 4)))
say_table(desc, "Mean, median and shape per skill")

for (v in c("background", "pref_role", "topic")) {
  tab <- table(mod[[v]])
  say_table(tab, paste("Frequency table:", v))
  small <- names(tab)[tab < 3]
  if (length(small)) say("FLAG (<3 students, cannot be predicted): ", paste(small, collapse = ", "))
}

# Observed roles vs the teacher's expectation of equal shares
obs <- table(mod$pref_role)
expct <- rep(sum(obs) / length(obs), length(obs))
say_table(rbind(observed = obs, expected_equal = round(expct, 1)), "pref_role: observed vs equal shares")
set.seed(SEED)
chi <- chisq.test(obs, simulate.p.value = TRUE, B = 5000)
say("Chi-square test against equal shares: p = ", signif(chi$p.value, 3),
    " (one class is one sample of possible classes)")

# Pitfall: mean vs median for total_score and skill_prog
say("total_score: mean = ", round(mean(mod$total_score), 2), ", median = ", median(mod$total_score))
say("skill_prog : mean = ", round(mean(mod$skill_prog), 2), ", median = ", median(mod$skill_prog))
say_table(table(mod$skill_prog), "skill_prog counts (1-5)")



say("\n=== STEP 4: RELATIONSHIPS ===")
# 1-5 values overlap on a scatter plot -> geom_jitter()
# spreads them slightly so we can see how many there are.
# The jitter is only drawn; r and the line use the original answers.
scatter <- function(x, y, file) {
  r  <- cor(mod[[x]], mod[[y]])
  rs <- cor(mod[[x]], mod[[y]], method = "spearman")
  set.seed(SEED)
  p <- ggplot(mod, aes(.data[[x]], .data[[y]])) +
    geom_jitter(width = 0.15, height = 0.15, alpha = 0.7, colour = "#2a7f62") +
    geom_smooth(method = "lm", formula = y ~ x, colour = "black", se = TRUE) +
    labs(title = sprintf("%s vs %s (r = %.2f)", y, x, r)) +
    theme_minimal()
  save_plot(p, file, 5, 4)
  say(sprintf("%-12s vs %-12s Pearson r = %5.2f | Spearman = %5.2f", x, y, r, rs))
}
scatter("skill_prog", "skill_ml",   "fig2a_prog_vs_ml.png")
scatter("skill_fin",  "skill_esg",  "fig2b_fin_vs_esg.png")
scatter("tech_score", "comm_score", "fig2c_tech_vs_comm.png")

# Memo question: the right question is about the slope AND its uncertainty
fit_tc <- lm(comm_score ~ tech_score, data = mod)
ci <- confint(fit_tc)["tech_score", ]
say(sprintf("Slope comm_score ~ tech_score = %.2f, 95%% CI [%.2f, %.2f], n = %d",
            coef(fit_tc)["tech_score"], ci[1], ci[2], nrow(mod)))



# TRAIN / TEST SPLIT (80/20, stratified by role, with the seed)

set.seed(SEED)
train_idx <- unlist(lapply(split(seq_len(nrow(mod)), mod$pref_role), function(i)
  i[sample.int(length(i), max(1, round(0.8 * length(i))))]))
train <- mod[train_idx, ]
test  <- mod[-train_idx, ]

f_role <- pref_role ~ skill_prog + skill_ml + skill_stats + skill_fin +
                      skill_esg + skill_viz + skill_comm


say("\n=== STEP 5: DECISION TREE ===")
nice <- c(skill_prog = "programming", skill_ml = "machine learning",
          skill_stats = "statistics", skill_fin = "finance",
          skill_esg = "sustainability/ESG", skill_viz = "visualisation",
          skill_comm = "communication")

fit_tree <- function(d) rpart(f_role, data = d, method = "class",
                              control = rpart.control(minsplit = 5, cp = 0.01))
tree <- fit_tree(train)
# one fixed colour per role, so both trees use the same colours
role_pal <- list("Reds", "Oranges", "Grays", "Greens")
png("figures/fig3_decision_tree.png", width = 1400, height = 900, res = 150)
rpart.plot(tree, roundint = FALSE, box.palette = role_pal, main = "Decision tree: preferred role from the seven skills")
invisible(dev.off())

root_sentence <- function(tr) {
  fr <- tr$frame
  if (nrow(fr) == 1) return("The tree makes no split: it predicts the most common role for everyone.")
  ylev <- attr(tr, "ylevels")
  lab  <- labels(tr)[which(rownames(fr) == "2")]
  var  <- trimws(sub("[<>=].*$", "", lab))
  val  <- as.numeric(sub("^[^0-9.]*", "", sub("^[^<>=]*[<>=]+", "", lab)))
  cond <- if (grepl("<", lab)) sprintf("rates their %s at %d or below", nice[var], floor(val))
          else sprintf("rates their %s at %d or above", nice[var], ceiling(val))
  sprintf("IF a student %s, THEN they most likely want the role '%s'; OTHERWISE '%s'.",
          cond, ylev[fr$yval[rownames(fr) == "2"]], ylev[fr$yval[rownames(fr) == "3"]])
}
say("Root node as a sentence: ", root_sentence(tree))

# Gini of the root node by hand
cnt <- table(train$pref_role)
p   <- cnt / sum(cnt)
say_table(cnt, "Class counts in the training set")
say("Gini(root) = 1 - sum(p^2) = 1 - (",
    paste(sprintf("%.3f^2", p), collapse = " + "), ") = ", round(1 - sum(p^2), 3))

# Instability: remove five random rows, refit, compare the root
root_var <- function(tr) if (nrow(tr$frame) > 1) as.character(tr$frame$var[1]) else "(no split)"
set.seed(SEED)
tree_5 <- fit_tree(train[-sample(nrow(train), 5), ])
png("figures/fig3b_tree_minus5rows.png", width = 1400, height = 900, res = 150)
rpart.plot(tree_5, roundint = FALSE, box.palette = role_pal, main = "Same tree after removing 5 random students")
invisible(dev.off())
say("Root split, full training set : ", root_var(tree))
say("Root split, 5 rows removed    : ", root_var(tree_5))
set.seed(SEED)
roots <- replicate(50, root_var(fit_tree(train[-sample(nrow(train), 5), ])))
say_table(sort(table(roots), decreasing = TRUE), "Root variable over 50 repeats of 'remove 5 rows'")



say("\n=== STEP 6: RANDOM FOREST ===")
set.seed(SEED)
rf <- randomForest(f_role, data = train, ntree = 500, importance = TRUE)
png("figures/fig4_variable_importance.png", width = 1400, height = 800, res = 150)
varImpPlot(rf, main = "Which skill predicts the preferred role?")
invisible(dev.off())
imp <- importance(rf)[, "MeanDecreaseAccuracy"]
say_table(round(sort(imp, decreasing = TRUE), 2), "Importance (mean decrease in accuracy)")
say("Most important skill: ", names(which.max(imp)))
# Is the winner stable? Refit the forest 50 times on the same data.
set.seed(SEED)
top_imp <- replicate(50, {
  m <- randomForest(f_role, data = train, ntree = 500, importance = TRUE)
  names(which.max(importance(m)[, "MeanDecreaseAccuracy"]))
})
say_table(table(top_imp), "Most important skill over 50 refits of the forest")

oob <- rf$err.rate[c(25, 100, 500), "OOB"] # out-of-bag error at 25, 100, 500 trees
say(sprintf("OOB error at ntree = 25: %.3f | 100: %.3f | 500: %.3f", oob[1], oob[2], oob[3]))
say("  = ", paste(round(oob * nrow(train)), collapse = " / "), " of ", nrow(train), " students wrong")
oob_df <- data.frame(trees = seq_len(nrow(rf$err.rate)), oob = rf$err.rate[, "OOB"])
p_oob <- ggplot(oob_df, aes(trees, oob)) + geom_line(colour = "#2a7f62") +
  labs(title = "Out-of-bag error flattens as trees are added",
       x = "Number of trees", y = "OOB error") + theme_minimal()
save_plot(p_oob, "fig4b_oob_error.png", 6, 3.5)

# Memo question: what if every student had answered 3 to everything?

all3 <- train; all3[skill_cols] <- 3L
tree3 <- rpart(f_role, data = all3, method = "class",
               control = rpart.control(minsplit = 5, cp = 0.01))
say("If everyone answered 3: tree splits = ", nrow(tree3$frame) - 1,
    "; it predicts '", names(which.max(cnt)), "' for everyone, accuracy = share of that role = ",
    round(max(cnt) / sum(cnt), 3), ". 500 trees cannot help: no tree can split on a constant.")



say("\n=== STEP 7: K-MEANS ===")
X <- scale(mod[skill_cols])

set.seed(SEED)
p_elbow <- fviz_nbclust(X, kmeans, method = "wss", k.max = 8, nstart = 25) +
  labs(title = "Elbow method (scaled skills)")
save_plot(p_elbow, "fig5_elbow.png", 6, 3.5)

k_tab <- data.frame(k = 2:5, within_SS = NA, between_over_total = NA, avg_silhouette = NA)
for (k in 2:5) {
  set.seed(SEED)
  km <- kmeans(X, centers = k, nstart = 25)
  k_tab[k - 1, 2:4] <- c(round(km$tot.withinss, 1),
                         round(km$betweenss / km$totss, 3),
                         round(mean(silhouette(km$cluster, dist(X))[, 3]), 3))
}
say_table(k_tab, "k-means for k = 2..5")

K <- 3   # elbow bends at 3, and 3 profiles match the 3 skills a team needs
set.seed(SEED)
km <- kmeans(X, centers = K, nstart = 25)
mod$cluster <- km$cluster

# Centroids back in the original 1-5 units
cent <- aggregate(mod[skill_cols], by = list(cluster = mod$cluster), FUN = mean)
cent[skill_cols] <- round(cent[skill_cols], 2)

# Name clusters: compare each cluster's tech / domain / comm to the class mean
z <- sapply(list(tech   = c("skill_prog", "skill_ml", "skill_stats"),
                 domain = c("skill_fin", "skill_esg"),
                 comm   = c("skill_viz", "skill_comm")),
            function(cols) rowMeans(km$centers[, cols, drop = FALSE]))
labels3 <- c(tech = "Quant-heavy", domain = "Finance/ESG domain", comm = "Communicators")
perms <- list(c(1,2,3), c(1,3,2), c(2,1,3), c(2,3,1), c(3,1,2), c(3,2,1))
best <- perms[[which.max(sapply(perms, function(pm) sum(z[cbind(1:3, pm)])))]]
cluster_names <- unname(labels3[best])
mod$profile <- factor(cluster_names[mod$cluster], levels = labels3)
cent$profile <- cluster_names[cent$cluster]
cent$size <- as.vector(table(mod$cluster))
say_table(cent[, c("cluster", "profile", "size", skill_cols)], "Cluster centroids (original 1-5 units)")
say_table(round(z, 2), "Cluster averages in standard deviations (tech / domain / comm)")

# The figure of what each profile looks like
prof_long <- data.frame(
  profile = rep(cent$profile, times = length(skill_cols)),
  skill   = factor(rep(skill_cols, each = K), levels = skill_cols),
  mean    = as.vector(as.matrix(cent[skill_cols])))
p_prof <- ggplot(prof_long, aes(skill, mean, fill = profile)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_fill_manual(values = c("Quant-heavy" = "#730761", "Finance/ESG domain" = "#01442d",
                               "Communicators" = "#93bc0b")) +
  scale_y_continuous(limits = c(0, 5)) +
  labs(title = "Three student profiles found in the data",
       x = NULL, y = "Average self-rating (1-5)", fill = NULL) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 30, hjust = 1),
                          legend.position = "top")
save_plot(p_prof, "fig6_cluster_profiles.png", 8, 4.5)

# Add total_score WITHOUT scaling, then WITH scaling
Xt_raw <- as.matrix(mod[c(skill_cols, "total_score")])
set.seed(SEED); km_raw    <- kmeans(Xt_raw, K, nstart = 25)
set.seed(SEED); km_scaled <- kmeans(scale(Xt_raw), K, nstart = 25)
var_share <- apply(Xt_raw, 2, var) / sum(apply(Xt_raw, 2, var))
say("Share of total variance carried by total_score (unscaled): ", round(var_share["total_score"], 2))
say_table(round(tapply(mod$total_score, km_raw$cluster, mean), 1),
          "UNSCALED with total_score: mean total_score per cluster")
say_table(round(tapply(mod$total_score, km_scaled$cluster, mean), 1),
          "SCALED with total_score: mean total_score per cluster")
say("R-squared of total_score on cluster | unscaled: ",
    round(summary(lm(mod$total_score ~ factor(km_raw$cluster)))$r.squared, 2),
    " | scaled: ", round(summary(lm(mod$total_score ~ factor(km_scaled$cluster)))$r.squared, 2),
    " | 7 skills only: ", round(summary(lm(mod$total_score ~ factor(km$cluster)))$r.squared, 2))

# Do the clusters agree with what students said about themselves?
say_table(table(profile = mod$profile, pref_role = mod$pref_role), "Cluster vs pref_role")

# Now, teams need DIFFERENT students 
# Rule: we aim for teams of 4 and go through the clusters from smallest to
# largest; giving each student (in random order) to the team that does not
# yet have someone from that cluster and has the fewest members.
# The straight-liner joins the cluster whose centroid is closest.
set.seed(SEED)
sl_rows <- dat[dat$student_id %in% straight, ]
if (nrow(sl_rows) > 0) {
  sl_z <- scale(sl_rows[skill_cols], center = attr(X, "scaled:center"),
                scale = attr(X, "scaled:scale"))
  sl_cl <- apply(sl_z, 1, function(r) which.min(colSums((t(km$centers) - r)^2)))
  sl_rows$cluster <- sl_cl
  sl_rows$profile <- factor(cluster_names[sl_cl], levels = labels3)
}
everyone <- rbind(mod[c("student_id", "cluster", "profile")],
                  sl_rows[c("student_id", "cluster", "profile")])
n_teams <- round(nrow(everyone) / 4)
team_of <- setNames(integer(nrow(everyone)), everyone$student_id)
has <- matrix(FALSE, n_teams, K)
size <- integer(n_teams)
for (cl in order(table(everyone$cluster))) {
  ids <- everyone$student_id[everyone$cluster == cl]
  for (id in ids[sample(length(ids))]) {
    score <- size + 100 * has[, cl]            # prefer teams without this cluster
    t <- which(score == min(score))[1]
    team_of[id] <- t; has[t, cl] <- TRUE; size[t] <- size[t] + 1
  }
}
everyone$team <- team_of[everyone$student_id]
everyone <- everyone[order(everyone$team, everyone$profile), ]
write.csv(everyone[c("team", "student_id", "profile")], "results/teams.csv", row.names = FALSE)
team_summary <- aggregate(student_id ~ team, everyone, function(x) paste(x, collapse = " "))
team_summary$profiles_covered <- tapply(everyone$profile, everyone$team, function(x) length(unique(x)))
team_comp <- table(team = everyone$team, profile = everyone$profile)
say_table(team_comp, "Team composition by profile")
say("Straight-liner ", paste(straight, collapse = ", "), " placed by nearest centroid in: ",
    paste(everyone$profile[everyone$student_id %in% straight], collapse = ", "))
say_table(team_summary, paste0("Proposed teams (", n_teams, " teams, IDs only)"))
say("Teams covering all ", K, " profiles: ", sum(team_summary$profiles_covered == K), " of ", n_teams)

# Profile coverage is not individual competence. Check each team member by
# member: is there someone who rates themselves 4 or 5 at coding, at finance
# or ESG, and at communication? The straight-liner does not count here.
chk <- merge(everyone, dat[c("student_id", skill_cols, "pref_role")], by = "student_id")
chk_s <- chk[!chk$student_id %in% straight, ]
any_by_team <- function(ok) as.vector(tapply(ok, chk_s$team, any))
team_check <- data.frame(
  team     = seq_len(n_teams),
  coder4   = any_by_team(chk_s$skill_prog >= 4),
  domain4  = any_by_team(pmax(chk_s$skill_fin, chk_s$skill_esg) >= 4),
  present4 = any_by_team(chk_s$skill_comm >= 4),
  wants_coder     = any_by_team(chk_s$pref_role == "Coder"),
  wants_analyst   = any_by_team(chk_s$pref_role == "Finance/ESG analyst"),
  wants_presenter = any_by_team(chk_s$pref_role == "Presenter"))
say_table(team_check, "Team check: a self-rating of 4+ and a volunteer for each role?")
say("Teams with a 4+ self-rating in all three areas: ",
    sum(rowSums(team_check[2:4]) == 3), " of ", n_teams)
say("Teams with a volunteer for all three roles: ",
    sum(rowSums(team_check[5:7]) == 3), " of ", n_teams)



say("\n=== STEP 8: EVALUATION ===")
say("Training set: ", nrow(train), " students | test set: ", nrow(test), " students")
say("One misclassified test student moves accuracy by ", round(100 / nrow(test), 1),
    " points (> 3) -> switch to 5-fold cross-validation")

pred_test <- predict(rf, test)
say("80/20 test accuracy (unreliable, shown for completeness): ",
    round(mean(pred_test == test$pref_role), 3))

# Baseline: always predict the most common role
base_role <- names(which.max(table(mod$pref_role)))
baseline  <- mean(mod$pref_role == base_role)
say("BASELINE: always predict '", base_role, "' -> accuracy ", round(baseline, 3))

# Stratified 5-fold cross-validation on the whole modelling set
set.seed(SEED)
folds <- integer(nrow(mod))
for (lev in levels(mod$pref_role)) {
  i <- which(mod$pref_role == lev)
  folds[i] <- sample(rep_len(1:5, length(i)))
}
cv_rf <- cv_tree <- factor(rep(NA, nrow(mod)), levels = levels(mod$pref_role))
for (f in 1:5) {
  tr <- mod[folds != f, ]; te <- mod[folds == f, ]
  tr$pref_role <- droplevels(tr$pref_role)      # a rare role may be absent
  m  <- randomForest(f_role, data = tr, ntree = 500)
  cv_rf[folds == f]   <- as.character(predict(m, te))
  cv_tree[folds == f] <- as.character(predict(fit_tree(tr), te, type = "class"))
}
# Safety check: every student must be predicted exactly once. 
stopifnot(!anyNA(cv_rf), !anyNA(cv_tree))
cm <- table(Predicted = cv_rf, Actual = mod$pref_role)
say_table(cm, "Confusion matrix, random forest, 5-fold CV")
recall    <- diag(cm) / colSums(cm)
precision <- diag(cm) / rowSums(cm)
per_class <- data.frame(n_students = as.vector(colSums(cm)),
                        precision = round(precision, 2),
                        recall = round(recall, 2))
say_table(per_class, "Per-class precision and recall (NaN = role never predicted)")
say("Students in the confusion matrix: ", sum(cm), " of ", nrow(mod))
say("Test-set roles in the 80/20 split: ",
    paste(names(table(test$pref_role)), table(test$pref_role), sep = " ", collapse = ", "))
say("Worst recall: '", names(which.min(recall)), "' | smallest class: '",
    names(which.min(colSums(cm))), "'")

train_acc <- mean(predict(rf, train) == train$pref_role)
cv_acc    <- mean(cv_rf == mod$pref_role)
say("Random forest TRAINING accuracy : ", round(train_acc, 3), " (memorised, not performance)")
say("Random forest 5-fold CV accuracy: ", round(cv_acc, 3))
say("Single tree   5-fold CV accuracy: ", round(mean(cv_tree == mod$pref_role), 3))
say("Correct out of ", nrow(mod), ": forest ", sum(cv_rf == mod$pref_role),
    ", tree ", sum(cv_tree == mod$pref_role), ", baseline ", sum(mod$pref_role == base_role))
say("One student moves CV accuracy by ", round(100 / nrow(mod), 1), " points")
say("Baseline accuracy               : ", round(baseline, 3))

# How much does the CV result depend on the random folds? Repeat it 20 times.
one_cv <- function() {
  fo <- integer(nrow(mod))
  for (lev in levels(mod$pref_role)) {
    i <- which(mod$pref_role == lev)
    fo[i] <- sample(rep_len(1:5, length(i)))
  }
  a <- b <- character(nrow(mod))
  for (f in 1:5) {
    tr <- mod[fo != f, ]; te <- mod[fo == f, ]
    tr$pref_role <- droplevels(tr$pref_role)
    a[fo == f] <- as.character(predict(randomForest(f_role, data = tr, ntree = 500), te))
    b[fo == f] <- as.character(predict(fit_tree(tr), te, type = "class"))
  }
  c(forest = mean(a == mod$pref_role), tree = mean(b == mod$pref_role))
}
set.seed(SEED)
rep_cv <- t(replicate(20, one_cv()))
say_table(round(apply(rep_cv, 2, function(x) c(mean = mean(x), min = min(x), max = max(x))), 3),
          "5-fold CV repeated 20 times with new folds")


# MEMO FIGURES generated

cols3 <- c("Quant-heavy" = "#730761", "Finance/ESG domain" = "#01442d", "Communicators" = "#93bc0b")
memo_theme <- theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.text = element_text(colour = "black"), plot.title = element_text(size = 9, face = "bold"),
        plot.title.position = "plot", plot.margin = ggplot2::margin(2, 4, 2, 2))
short <- c("Program-\nming", "Machine\nlearning", "Statistics", "Finance", "ESG",
           "Visuali-\nsation", "Communi-\ncation")
prof_long$lab <- factor(short[as.integer(prof_long$skill)], levels = short)
prof_long$profile <- factor(prof_long$profile, levels = names(cols3))
prof_n <- setNames(sprintf("%s (n = %d)", names(cols3), cent$size[match(names(cols3), cent$profile)]),
                   names(cols3))
m1 <- ggplot(prof_long, aes(lab, mean, fill = profile)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_fill_manual(values = cols3, labels = prof_n) +
  scale_y_continuous(limits = c(0, 5), expand = c(0, 0)) +
  labs(x = NULL, y = "Mean self-rating (1-5)", fill = NULL) + memo_theme +
  theme(legend.position = "top", legend.key.size = unit(8, "pt"),
        legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.spacing = unit(2, "pt"))
ggsave("figures/memo_fig1_profiles.pdf", m1, width = 4.7, height = 2.35)

m2a <- ggplot(mod, aes(factor(skill_prog, levels = 1:5))) +
  geom_bar(fill = "#02586a", width = 0.8) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.3, size = 2.8) +
  scale_x_discrete(drop = FALSE) + scale_y_continuous(limits = c(0, 17), expand = c(0, 0)) +
  labs(title = "(a) Programming ratings", x = "Self-rating", y = "Students") + memo_theme
ggsave("figures/memo_fig2a.pdf", m2a, width = 2.2, height = 1.75)

root_df <- as.data.frame(table(skill = roots))
root_df$skill <- factor(c(skill_comm = "Communication", skill_prog = "Programming",
                          skill_ml = "Machine learning")[as.character(root_df$skill)])
m2b <- ggplot(root_df, aes(Freq, reorder(skill, Freq))) +
  geom_col(fill = "#02586a", width = 0.65) +
  geom_text(aes(label = Freq), hjust = -0.3, size = 2.8) +
  scale_x_continuous(limits = c(0, 36), expand = c(0, 0)) +
  labs(title = "(b) First split over 50 refits", x = "Trees", y = NULL) + memo_theme +
  theme(panel.grid.major.y = element_blank())
ggsave("figures/memo_fig2b.pdf", m2b, width = 2.45, height = 1.75)

acc_df <- data.frame(model = factor(c("Always Coder", "Single tree", "Random forest"),
                                    levels = c("Always Coder", "Single tree", "Random forest")),
                     acc = 100 * c(baseline, mean(cv_tree == mod$pref_role), cv_acc))
m2c <- ggplot(acc_df, aes(acc, model, fill = model)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.0f%%", acc)), hjust = -0.15, size = 2.8) +
  scale_fill_manual(values = c("grey65", "#02586a", "#02586a")) +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75), expand = c(0, 0)) +
  labs(title = "(c) Correct role, 5-fold CV", x = "% of 43 students", y = NULL) + memo_theme +
  theme(panel.grid.major.y = element_blank())
ggsave("figures/memo_fig2c.pdf", m2c, width = 2.45, height = 1.75)


# Saved session info so results can be reproduced

writeLines(capture.output(sessionInfo()), "results/sessionInfo.txt")
say("\nDone. Figures in figures/, numbers in ", NUM_FILE)


# To run this script, you need the following packages installed: ggplot2, dplyr, tidyr, rpart, rpart.plot, randomForest, cluster, factoextra.
# then type in the terminal: source(file.choose(), chdir = TRUE)
# then enter the file name: assign_team_profiles.R