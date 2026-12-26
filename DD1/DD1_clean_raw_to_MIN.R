# =====================================================================================
# Exp. 1: from the raw Qualtrics data (DD1_RAW_shared.sav) to the analysis file (DD1_MIN.sav)
#
# Input : DD1_RAW_shared.sav  (raw answers of all 203 participants)
# Output: DD1_MIN_rebuilt.sav (same variables, coding and value labels as DD1_MIN.sav)
#
# reproduce_original = TRUE  gives the values stored in DD1_MIN.sav, including the BMI values and the
#                            one geometric mean listed in sections 1 and 2.
# reproduce_original = FALSE computes all values with the rules below.
# =====================================================================================

if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}
reproduce_original <- TRUE

library(haven)

raw <- read_sav("DD1_RAW_shared.sav")
num <- function(x) as.numeric(zap_labels(x))
chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
S   <- raw$Subject

# -------------------------------------------------------------------------------------
# 1. Discounting: Monetary Choice Questionnaire (MCQ; Kirby et al., 1999) and Food Choice
#    Questionnaire (FCQ; Hendrickson et al., 2015). 27 items each, 9 per reward size.
#    Answer codes: 1 = smaller immediate reward (SIR), 2 = larger delayed reward (LDR).
#    Scoring as in the scoring sheets (DD1_MCQ.xlsx, DD1_FCQ.xlsx): the 9 items of a reward size are
#    ordered by their k at indifference; ten candidate ks are considered (lowest item k, geometric means
#    of adjacent item ks, highest item k); the k estimate is the geometric mean of the candidate ks that
#    predict the largest number of the 9 choices (Kirby & Petry, 2004).
# -------------------------------------------------------------------------------------
mcq_k <- c(`1`=.00016, `2`=.006, `3`=.006, `4`=.25, `5`=.041, `6`=.0004, `7`=.1, `8`=.1, `9`=.00016,
           `10`=.006, `11`=.25, `12`=.001, `13`=.00016, `14`=.041, `15`=.0025, `16`=.0025, `17`=.0004,
           `18`=.016, `19`=.1, `20`=.0004, `21`=.016, `22`=.0025, `23`=.041, `24`=.001, `25`=.016,
           `26`=.001, `27`=.25)
mcq_items <- list(small  = c(13, 20, 26, 22, 3, 18, 5, 7, 11),
                  medium = c(1, 6, 24, 16, 10, 21, 14, 8, 27),
                  large  = c(9, 17, 12, 15, 2, 25, 23, 19, 4))
# FCQ items per size, from highest to lowest k (delays in hours), and the ten candidate ks
fcq_items <- list(large  = c(4, 19, 23, 25, 2, 15, 12, 17, 9),
                  medium = c(27, 8, 14, 21, 10, 16, 24, 6, 1),
                  small  = c(11, 7, 5, 18, 3, 22, 26, 20, 13))
fcq_cand  <- c(.854, .623, .416, .349, .253, .183, .15, .107, .0464, .0252)      # 9 ... 0 SIR choices

geomean <- function(x) exp(mean(log(x)))
kirby_k <- function(ldr, cand) {   # ldr: 9 choices (1 = LDR), highest to lowest item k
  if (anyNA(ldr)) return(NA_real_)
  cons <- sapply(9:0, function(E) sum(ldr == c(rep(1, 9 - E), rep(0, E))) / 9)
  geomean(cand[abs(cons - max(cons)) < 1e-9])
}
ldr_of <- function(prefix, items) sapply(items, function(i) as.numeric(num(raw[[paste0(prefix, i)]]) == 2))
score_mcq <- function(size) {
  it <- mcq_items[[size]]; ks <- mcq_k[as.character(it)]; o <- order(ks, decreasing = TRUE)
  ka <- rev(ks[o]); cand <- rev(c(ka[1], sqrt(ka[-9] * ka[-1]), ka[9]))
  apply(ldr_of("MD", it)[, o, drop = FALSE], 1, kirby_k, cand = cand)
}
score_fcq <- function(size) apply(ldr_of("FD", fcq_items[[size]]), 1, kirby_k, cand = fcq_cand)

DD_small_k <- score_mcq("small"); DD_medium_k <- score_mcq("medium"); DD_large_k <- score_mcq("large")
FD_small_k <- score_fcq("small"); FD_medium_k <- score_fcq("medium"); FD_large_k <- score_fcq("large")
geo3 <- function(a, b, c) exp((log(a) + log(b) + log(c)) / 3)
DD_geomean <- geo3(DD_small_k, DD_medium_k, DD_large_k)
FD_geomean <- round(geo3(FD_small_k, FD_medium_k, FD_large_k), 9)   # food: geometric mean of the unrounded ks
FD_small_k <- round(FD_small_k, 4); FD_medium_k <- round(FD_medium_k, 4); FD_large_k <- round(FD_large_k, 4)
if (reproduce_original) DD_geomean[S == 201] <- 0.00394

# -------------------------------------------------------------------------------------
# 2. Other variables
# -------------------------------------------------------------------------------------
# condition: block shown by the randomiser (income slider with a mean of $125,000 = poorer, $50,000 = richer)
condition <- ifelse(chr(raw$DO_BR_FL_15) == "ManipulationPOOR", 0, ifelse(chr(raw$DO_BR_FL_15) == "ManipulationRICH", 1, NA))
Order     <- ifelse(chr(raw$DO_BR_FL_6) == "MDblock|FDblock", 1, 2)               # 1 = money task first

# income: slider answer of the condition shown
Income <- ifelse(is.na(num(raw$MPoor_1)), num(raw$MRich_1), num(raw$MPoor_1))

# personal income: modified OECD equivalence scale (1 + 0.5 per further adult + 0.3 per child),
# at least 1 adult (the respondent)
to_n     <- function(x) { v <- suppressWarnings(as.numeric(chr(x))); ifelse(is.na(v), 0, v) }
adults   <- pmax(to_n(raw$Household_1_TEXT), 1)
children <- to_n(raw$Household_2_TEXT)
Income_contr <- Income / (1 + 0.5 * (adults - 1) + 0.3 * children)
logincome    <- ifelse(!is.na(Income_contr) & Income_contr > 0, log10(Income_contr), NA)

# personal relative deprivation (Callan et al., 2008): items 1 and 2, and items 4 and 5 reversed;
# item 3 is the attention check ("Choose the answer 'Somewhat Agree'")
relative_depr <- num(raw$Rel._scale_1) + num(raw$Rel._scale_2) + (8 - num(raw$Rel._scale_4)) + (8 - num(raw$Rel._scale_5))

# BMI from free-text height (feet and inches) and weight (pounds)
parse_height_in <- function(s) {
  t <- tolower(trimws(chr(s))); t <- gsub(",", ".", t); t <- gsub("two", "2", t)
  sapply(t, function(x) {
    if (x == "") return(NA_real_)
    if (grepl("^[0-9]+(\\.[0-9]+)? ?(m|cm)$", x) || grepl("^1[0-9]{2}$", x) || grepl("^1\\.[5-9][0-9]?$", x)) {
      v <- as.numeric(sub(" ?(m|cm)$", "", x)); return(if (v > 3) v / 2.54 else v * 39.3701)   # metric
    }
    n <- as.numeric(regmatches(x, gregexpr("[0-9]+(\\.[0-9]+)?", x))[[1]])
    if (length(n) == 0) return(NA_real_)
    if (length(n) >= 2) return(n[1] * 12 + n[2])                                   # 5'8", 5 ft 8
    if (grepl("^[4-7]\\.[0-9]{1,2}$", x)) {                                          # 5.8 = 5 ft 8 in
      p <- strsplit(x, ".", fixed = TRUE)[[1]]; inch <- as.numeric(p[2])
      if (inch > 11) inch <- as.numeric(sub("^([0-9])([0-9])$", "\\1.\\2", p[2]))
      return(as.numeric(p[1]) * 12 + inch)
    }
    v <- n[1]
    if (v <= 8) return(v * 12)                                                       # feet only
    if (v >= 48 && v <= 90) return(v)                                                # inches
    NA_real_
  }, USE.NAMES = FALSE)
}
height_in <- parse_height_in(raw$Height)
metric    <- grepl("m$|^1[0-9]{2}$|^1[.,][5-9]", tolower(trimws(chr(raw$Height))))
weight    <- suppressWarnings(as.numeric(gsub(",", ".", sub("^([0-9.,]+).*$", "\\1", chr(raw$Weight)))))
BMI <- ifelse(metric, weight / (height_in / 39.3701)^2, 703 * weight / height_in^2)  # metric: weight in kg
BMI[!is.na(BMI) & (BMI < 12 | BMI > 80)] <- NA
if (reproduce_original) {
  # BMI values in DD1_MIN.sav that differ from the rule above
  bmi_orig <- c(`33` = 31.173071754904594, `95` = 22.456944444444442, `100` = NA, `112` = 24.938457403923675,
                `123` = 21.246222222222222, `157` = 65.29321116201582, `188` = 8.391007418223484,
                `195` = 33.469549692521326, `201` = 24.207988980716255)
  for (s in names(bmi_orig)) BMI[S == as.numeric(s)] <- bmi_orig[[s]]
}

Gender <- ifelse(num(raw$Gender) == 1, 0, ifelse(num(raw$Gender) == 2, 1, NA))      # 0 = male, 1 = female; other = NA
Age    <- suppressWarnings(as.numeric(chr(raw$Age)))

# -------------------------------------------------------------------------------------
# 3. Exclusions
#    outliers = 1: excluded at data screening (attention check and consistency of the MCQ; Subjects 5, 109,
#    157, 188). outliers = 2: income of 0.
#    filter_MAD: filter = 1 and log10 personal income within 3 MAD of the median (MAD scaled by 1.4826;
#    Leys et al., 2013; computed in the participants with filter = 1 and income > 0).
# -------------------------------------------------------------------------------------
screened_out <- c(5, 109, 157, 188)
outliers   <- ifelse(S %in% screened_out, 1, ifelse(!is.na(Income) & Income == 0, 2, NA))
filter     <- ifelse(S %in% screened_out, 0, 1)
ok_inc     <- filter == 1 & !is.na(logincome)
med        <- median(logincome[ok_inc]); mad_s <- mad(logincome[ok_inc])
filter_MAD <- ifelse(ok_inc & abs(logincome - med) <= 3 * mad_s, 1, 0)

# -------------------------------------------------------------------------------------
# 4. Assemble, label and save (same variable order, names and value labels as DD1_MIN.sav)
# -------------------------------------------------------------------------------------
lab <- function(x, labels) labelled(as.numeric(x), labels = labels)
selected <- c(`Not Selected` = 0, Selected = 1)

MIN <- data.frame(
  Subject = S,
  condition = lab(condition, c(poor = 0, rich = 1)),
  relative_depr = relative_depr,
  LN_DD_small = log(DD_small_k), LN_DD_medium = log(DD_medium_k), LN_DD_large = log(DD_large_k),
  LN_FD_small = log(FD_small_k), LN_FD_medium = log(FD_medium_k), LN_FD_large = log(FD_large_k),
  Hunger = lab(num(raw$Hunger), setNames(1:7, c("Not at all hungry  1", as.character(2:6), "Very hungry  7"))),
  Age = Age,
  BMI = BMI,
  Ethnicity = lab(num(raw$Ethnicity), c(`White American` = 1, `African American` = 2, `Hispanic/Latino American` = 3, `Asian American` = 4, Other = 5)),
  Education = lab(num(raw$Education), c(`No formal qualifications` = 1, `Secondary school / GCSE` = 2, `College / A levels` = 3,
                                       `Undergraduate Degree (BA/Bsc/other)` = 4, `Graduate Degree (MA/MSc/MPhil/other)` = 5,
                                       `Doctorate Degree (PhD/MD/other)` = 6)),
  Employment = lab(num(raw$Employment), c(`No, I'm unemployed` = 1, `Yes, full-time` = 2, `Yes, part-time` = 3, Other = 4)),
  Gender = lab(Gender, c(male = 0, female = 1)),
  Order = lab(Order, c(MF = 1, FM = 2)),
  Check2 = lab(num(raw$CHECK2), c(Yes = 1, No = 2, `Don't know` = 3)),
  DD_small_k = DD_small_k, DD_medium_k = DD_medium_k, DD_large_k = DD_large_k, DD_geomean = DD_geomean,
  FD_small_k = FD_small_k, FD_medium_k = FD_medium_k, FD_large_k = FD_large_k, FD_geomean = FD_geomean,
  LN_DD_overall = log(DD_geomean), LN_FD_overall = log(FD_geomean),
  Income = Income, Income_contr = Income_contr, logincome = logincome,
  outliers = lab(outliers, c(MCQ_inconsistent = 1, outcome_outliers = 2)),
  filter_MAD = lab(filter_MAD, selected),
  filter = lab(filter, selected),
  stringsAsFactors = FALSE)
MIN <- MIN[order(MIN$Subject), ]

write_sav(MIN, "DD1_MIN_rebuilt.sav")
cat("Excluded at screening:", sum(filter == 0), " | income 0 / outlier:",
    sum(filter == 1 & filter_MAD == 0), " | analysed N =", sum(filter_MAD == 1), "\n")
