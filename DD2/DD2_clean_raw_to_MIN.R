# =====================================================================================
# Exp. 2: from the raw Qualtrics data (DD2_RAW_shared.sav) to the analysis file (DD2_MIN.sav)
#
# Input : DD2_RAW_shared.sav  (raw answers of all 307 participants)
# Output: DD2_MIN_rebuilt.sav (same variables, coding and value labels as DD2_MIN.sav)
#
# reproduce_original = TRUE  gives the values stored in DD2_MIN.sav, including their rounding and the
#                            hand-coded values listed below.
# reproduce_original = FALSE computes all values with the rules below.
# =====================================================================================

if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}
reproduce_original <- TRUE

library(haven)

raw <- read_sav("DD2_RAW_shared.sav")
num <- function(x) as.numeric(zap_labels(x))
chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
S   <- raw$Subject

# -------------------------------------------------------------------------------------
# 1. Discounting: Monetary Choice Questionnaire (MCQ; Kirby et al., 1999) and the food version
#    (Food Choice Questionnaire, FCQ; Hendrickson et al., 2015). 27 items each, 9 per reward size.
#    Answer codes: 1 = smaller immediate reward (SIR), 2 = larger delayed reward (LDR).
#    Scoring as in the scoring spreadsheets (DD2_MCQ.xlsx, DD2_FCQ.xlsx): the 9 items of a reward size
#    are ordered by their k at indifference; ten candidate ks are considered (lowest item k, geometric
#    means of adjacent item ks, highest item k); the k estimate is the geometric mean of the candidate
#    ks that predict the largest number of the 9 choices (Kirby & Petry, 2004).
# -------------------------------------------------------------------------------------
mcq_k <- c(`1`=.00016, `2`=.006, `3`=.006, `4`=.25, `5`=.041, `6`=.0004, `7`=.1, `8`=.1, `9`=.00016,
           `10`=.006, `11`=.25, `12`=.001, `13`=.00016, `14`=.041, `15`=.0025, `16`=.0025, `17`=.0004,
           `18`=.016, `19`=.1, `20`=.0004, `21`=.016, `22`=.0025, `23`=.041, `24`=.001, `25`=.016,
           `26`=.001, `27`=.25)
mcq_items <- list(small  = c(13, 20, 26, 22, 3, 18, 5, 7, 11),
                  medium = c(1, 6, 24, 16, 10, 21, 14, 8, 27),
                  large  = c(9, 17, 12, 15, 2, 25, 23, 19, 4))
# FCQ items per size, from highest to lowest k (delays in hours), and the ten candidate ks of the sheet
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
FD_geomean <- geo3(FD_small_k, FD_medium_k, FD_large_k)

if (reproduce_original) {
  # rounding as stored in DD2_MIN.sav (money k: 5 decimals, Subjects 303-307: 9 decimals;
  # food k: 4 decimals, food geomean: 9 decimals)
  late <- S %in% 303:307
  for (v in c("DD_small_k", "DD_medium_k", "DD_large_k", "DD_geomean"))
    assign(v, ifelse(late, round(get(v), 9), round(get(v), 5)))
  FD_small_k <- round(FD_small_k, 4); FD_medium_k <- round(FD_medium_k, 4); FD_large_k <- round(FD_large_k, 4)
  FD_geomean <- round(FD_geomean, 9)
}

# -------------------------------------------------------------------------------------
# 2. Other variables
# -------------------------------------------------------------------------------------
# condition (1 = poorer, 2 = similar, 3 = richer)
Condition <- num(raw$Condition)

# income: free-text answer (Q86), e.g. "$45,000", "45000", "45k"
parse_income <- function(s) {
  t <- tolower(gsub(" ", "", chr(s)))
  sapply(t, function(x) {
    m <- regmatches(x, regexpr("[0-9][0-9,.]*", x)); if (length(m) == 0) return(NA_real_)
    v <- gsub(",", "", m)
    if (grepl("^[0-9]+\\.[0-9]{3}$", v)) v <- gsub(".", "", v, fixed = TRUE)   # 33.000 = 33000
    v <- as.numeric(v)
    if (grepl("k", x) && v < 1000) v <- v * 1000
    v
  }, USE.NAMES = FALSE)
}
Income <- parse_income(raw$Q86)
Income[S == 15]  <- 105000        # "105,00"
Income[S == 150] <- 0             # "None, I am a student."

# personal income: modified OECD equivalence scale (1 + 0.5 per further adult + 0.3 per child);
# non-numeric household entries count as 0, and at least 1 adult (the respondent)
to_n     <- function(x) { v <- suppressWarnings(as.numeric(chr(x))); ifelse(is.na(v), 0, v) }
adults   <- pmax(to_n(raw$Household_1_TEXT), 1)
children <- to_n(raw$Household_2_TEXT)
bad_hh   <- adults > 20 | children > 20                       # e.g. 1200 adults / 13000 children: not usable
adults[bad_hh] <- 1; children[bad_hh] <- 0
Income_contr <- Income / (1 + 0.5 * (adults - 1) + 0.3 * children)
logincome    <- ifelse(!is.na(Income_contr) & Income_contr > 0, log10(Income_contr), NA)
sqincome     <- sqrt(Income_contr)
if (reproduce_original) { logincome[bad_hh] <- NA; sqincome[bad_hh] <- NA }   # missing in DD2_MIN.sav

# BMI from free-text height and weight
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
    if (grepl("^[4-7]\\.[0-9]{1,2}$", x)) {                                          # 5.8 = 5 ft 8 in, 5.70 = 5 ft 7.0 in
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
weight[!is.na(weight) & weight > 600] <- weight[!is.na(weight) & weight > 600] / 10   # 1990 = 199.0
BMI <- ifelse(metric, weight / (height_in / 39.3701)^2, 703 * weight / height_in^2)  # metric: weight in kg
BMI[!is.na(BMI) & (BMI < 12 | BMI > 80)] <- NA
if (reproduce_original) {
  # BMI values in DD2_MIN.sav that differ from the rules above
  bmi_orig <- c(`58` = 18.8009309027, `111` = 18.5702084196, `126` = 21.4719557781, `130` = 19.5640074212, `241` = 32.8870572511, `276` = 37.2013510978, `283` = 22.2418745543, `285` = 18.5859637879, `298` = 28.8872452334, `303` = 23.1405008139, `304` = 14.9397874852)
  for (s in names(bmi_orig)) BMI[S == as.numeric(s)] <- bmi_orig[[s]]
}

Gender <- ifelse(num(raw$Gender) %in% 1:2, num(raw$Gender), NA)                     # 1 = male, 2 = female; other = NA
Age    <- suppressWarnings(as.numeric(chr(raw$Age)))

# scales (the attention-check items Q83_3 and Q126_10 are not part of the scales)
rv <- function(x) 8 - num(x)
Total_ChildSES  <- num(raw$Q83_1) + num(raw$Q83_2) + num(raw$Q83_4)
Total_Anxiety   <- num(raw$Q75_1) + num(raw$Q75_2) + num(raw$Q75_3) + num(raw$Q75_4)
Total_Control_R <- rv(raw$Q78_1) + rv(raw$Q78_2) + rv(raw$Q78_3) + rv(raw$Q78_4) + rv(raw$Q78_5) + rv(raw$Q78_6)
Total_SSC       <- rv(raw$Q126_1) + rv(raw$Q126_2) + num(raw$Q126_3) + rv(raw$Q126_4) + rv(raw$Q126_5) +
                   num(raw$Q126_6) + rv(raw$Q126_7) + rv(raw$Q126_8) + rv(raw$Q126_9) + rv(raw$Q126_11)

# -------------------------------------------------------------------------------------
# 3. Exclusions
#    filter_out 1-6: exclusion decisions made by reading the answers (essay, consistency of the MCQ,
#    attention checks Q83_3 and Q126_10, suspicion); these are judgements and are listed per participant.
#    filter_MAD: filter = 1 and income usable and log10 personal income within 3 MAD of the median
#    (MAD scaled by 1.4826; Leys et al., 2013; computed in the participants with filter = 1 and income > 0).
#    filter_out 8 = income outlier or income of 0.
# -------------------------------------------------------------------------------------
manual_exclusion <- c(`30` = 3, `42` = 3, `54` = 5, `78` = 3, `108` = 5, `142` = 3, `175` = 6, `187` = 1,
                      `188` = 1, `200` = 2, `239` = 1, `299` = 1, `303` = 4)
filter_out <- unname(manual_exclusion[as.character(S)])
filter     <- ifelse(is.na(filter_out), 1, 0)
ok_inc     <- filter == 1 & !is.na(logincome)
med        <- median(logincome[ok_inc]); mad_s <- mad(logincome[ok_inc])
filter_MAD <- ifelse(ok_inc & abs(logincome - med) <= 3 * mad_s, 1, 0)
if (reproduce_original) filter_MAD[S %in% c(26, 247)] <- 1   # included in DD2_MIN.sav (-3.3 and -4.0 MAD)
filter_out[filter == 1 & filter_MAD == 0 & !is.na(Income)] <- 8

# -------------------------------------------------------------------------------------
# 4. Assemble, label and save (same variable order, names and value labels as DD2_MIN.sav)
# -------------------------------------------------------------------------------------
lab <- function(x, labels) labelled(as.numeric(x), labels = labels)
num10 <- function(lo, hi) setNames(1:10, c(lo, as.character(2:9), hi))

MIN <- data.frame(
  Subject = S,
  filter_out = lab(filter_out, c(`bullshit text` = 1, suspicuous = 2, inconsistent = 3, `bullshit text + inconsistent` = 4,
                                 `bullshit text + control questions wrong` = 5, `2 control questions wrong` = 6,
                                 `did not follow instructions` = 7, `income outlier` = 8)),
  filter = filter, filter_MAD = filter_MAD,
  Condition = lab(Condition, c(poor = 1, similar = 2, rich = 3)),
  Income = Income, Income_contr = Income_contr, logincome = logincome, sqincome = sqincome,
  LN_DD_small = log(DD_small_k), LN_DD_medium = log(DD_medium_k), LN_DD_large = log(DD_large_k),
  LN_FD_small = log(FD_small_k), LN_FD_medium = log(FD_medium_k), LN_FD_large = log(FD_large_k),
  Hunger = lab(num(raw$Q89), num10("Not at all hungry  1", "Very hungry  10")),
  BMI = BMI,
  Gender = lab(Gender, c(male = 1, female = 2)),
  Age = Age,
  Total_SSC = Total_SSC, Total_ChildSES = Total_ChildSES, Total_Anxiety = Total_Anxiety, Total_Control_R = Total_Control_R,
  Education = lab(num(raw$Education), c(`No formal qualifications` = 1, `Secondary school / GCSE` = 2, `College / A levels` = 3,
                                       `Undergraduate Degree (BA/Bsc/other)` = 4, `Graduate Degree (MA/MSc/MPhil/other)` = 5,
                                       `Doctorate Degree (PhD/MD/other)` = 6)),
  Ethnicity = lab(num(raw$Ethnicity), c(`White American` = 1, `African American` = 2, `Hispanic/Latino American` = 3, `Asian American` = 4, Other = 5)),
  Order = lab(num(raw$Order), c(MF = 1, FM = 2)),
  Money_easy = num(raw$Q79_1), Money_fun = num(raw$Q79_2), Money_boring = num(raw$Q79_3), Money_engaging = num(raw$Q79_4), Money_difficult = num(raw$Q79_5),
  Food_easy = num(raw$Q81_1), Food_fun = num(raw$Q81_2), Food_boring = num(raw$Q81_3), Food_engaging = num(raw$Q81_4), Food_difficult = num(raw$Q81_5),
  Check2 = lab(num(raw$Check2), c(Yes = 1, No = 2, `Don't know` = 3)),
  Feedback_surprise      = lab(num(raw$Q90), num10("Not at all  1", "Completely  10")),
  Feedback_believability = lab(num(raw$Q87), num10("Not at all  1", "Completely  10")),
  DD_small_k = DD_small_k, DD_medium_k = DD_medium_k, DD_large_k = DD_large_k, DD_geomean = DD_geomean,
  FD_small_k = FD_small_k, FD_medium_k = FD_medium_k, FD_large_k = FD_large_k, FD_geomean = FD_geomean,
  LN_DD_overall = log(DD_geomean), LN_FD_overall = log(FD_geomean),
  stringsAsFactors = FALSE)
MIN <- MIN[order(MIN$Subject), ]

write_sav(MIN, "DD2_MIN_rebuilt.sav")
cat("Excluded on reading the answers:", sum(filter == 0), " | income 0 / missing / outlier:",
    sum(filter == 1 & filter_MAD == 0), " | analysed N =", sum(filter_MAD == 1), "\n")
