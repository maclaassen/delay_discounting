# =====================================================================================
# Exp. 3: from the raw Qualtrics data (DD3_RAW_shared.sav) to the analysis file (DD3_MIN.sav)
#
# Input : DD3_RAW_shared.sav  (raw answers of all 410 participants)
# Output: DD3_MIN_rebuilt.sav (same variables, coding and value labels as DD3_MIN.sav)
#
# reproduce_original = TRUE  gives the values stored in DD3_MIN.sav, including their rounding and the
#                            hand-coded values listed below.
# reproduce_original = FALSE computes all values with the rules below.
# =====================================================================================

reproduce_original <- TRUE

if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}
library(haven)

raw <- read_sav("DD3_RAW_shared.sav")
num <- function(x) as.numeric(zap_labels(x))
chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
pp  <- raw$pp

# -------------------------------------------------------------------------------------
# 1. Discounting: Monetary Choice Questionnaire (MCQ; Kirby et al., 1999) and the food version
#    (Food Choice Questionnaire, FCQ; Hendrickson et al., 2015). 27 items each, 9 per reward size.
#    Answer codes: 1 = smaller immediate reward (SIR), 2 = larger delayed reward (LDR).
#    Scoring as in the scoring spreadsheets (DD3_MCQ.xlsx, DD3_FCQ.xlsx): the 9 items of a reward size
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
fcq_items <- list(large  = c(4, 19, 23, 25, 2, 15, 12, 17, 9),          # highest to lowest k (delays in hours)
                  medium = c(27, 8, 14, 21, 10, 16, 24, 6, 1),
                  small  = c(11, 7, 5, 18, 3, 22, 26, 20, 13))
fcq_cand  <- c(.854, .623, .416, .349, .253, .183, .15, .107, .0464, .0252)  # 9 ... 0 SIR choices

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
DD_geomean_k <- geo3(DD_small_k, DD_medium_k, DD_large_k)
FD_geomean_k <- geo3(FD_small_k, FD_medium_k, FD_large_k)
if (reproduce_original) {   # rounding as stored in DD3_MIN.sav
  DD_small_k <- round(DD_small_k, 9); DD_medium_k <- round(DD_medium_k, 9); DD_large_k <- round(DD_large_k, 9)
  DD_geomean_k <- round(DD_geomean_k, 9)
  FD_small_k <- round(FD_small_k, 4); FD_medium_k <- round(FD_medium_k, 4); FD_large_k <- round(FD_large_k, 4)
  FD_geomean_k <- round(FD_geomean_k, 9)
}

# -------------------------------------------------------------------------------------
# 2. Other variables
# -------------------------------------------------------------------------------------
Condition <- ifelse(num(raw$FL_15_DO_ManipulationLOW) %in% 1, 1,
             ifelse(num(raw$FL_15_DO_ManipulationControl) %in% 1, 2,
             ifelse(num(raw$FL_15_DO_ManipulationHIGH) %in% 1, 3, NA)))               # 1 poorer, 2 control, 3 richer
PoorVsRich          <- c(-1, 0, 1)[Condition]
ControlVsPoororRich <- c(-1, 2, -1)[Condition]
ordercent <- ifelse(num(raw$FL_6_DO_MDblock) == 1, -0.5, 0.5)                          # -0.5 = money task first

# subjective social status (MacArthur ladder): vertical click position on the ladder image -> rung
# (only clicks on the ladder itself, region 1, are used)
ladder_y <- num(raw$MC_ladder_1_y)
rung <- function(y) {
  brks <- list(c(63, 69, 10), c(78, 78, 9.5), c(85, 104, 9), c(110, 110, 8.5), c(120, 133, 8), c(141, 141, 7.5),
               c(145, 165, 7), c(171, 174, 6.5), c(177, 197, 6), c(198, 204, 5.5), c(209, 227, 5), c(232, 236, 4.5),
               c(237, 258, 4), c(262, 266, 3.5), c(276, 285, 3), c(291, 294, 2.5), c(305, 316, 2), c(330, 330, 1.5),
               c(338, 351, 1))
  sapply(y, function(v) { if (is.na(v)) return(NA_real_); for (b in brks) if (v >= b[1] && v <= b[2]) return(b[3]); NA_real_ })
}
SubjSES_USE <- ifelse(num(raw$MC_ladder_Region__1) %in% 1, rung(ladder_y), NA)
# clicks next to the ladder image (MC_ladder_Other) were assigned to a rung by hand, by their height
sss_hand <- c(`20` = 9, `28` = 4, `53` = 3, `70` = 3, `98` = 6, `99` = 2.5, `123` = 2, `137` = 7, `155` = 6, `167` = 6, `183` = 8, `213` = 4, `260` = 3, `264` = 2, `267` = 5.5, `285` = 7, `312` = 7, `314` = 5.5, `334` = 5, `338` = 4, `403` = 7)
for (p in names(sss_hand)) SubjSES_USE[pp == as.numeric(p)] <- sss_hand[[p]]
if (reproduce_original) SubjSES_USE[pp == 405] <- NA   # missing in DD3_MIN.sav (excluded participant)

# income (numeric answer) per household member: modified OECD equivalence scale (1 + 0.5 per further adult
# + 0.3 per child); non-numeric household entries ("-") count as 0, and at least 1 adult (the respondent)
to_n     <- function(x) { v <- suppressWarnings(as.numeric(chr(x))); ifelse(is.na(v), 0, v) }
adults   <- pmax(to_n(raw$Household_1), 1)
children <- to_n(raw$Household_2)
householdsize_eq <- 1 + 0.5 * (adults - 1) + 0.3 * children
Income       <- num(raw$Income)
Income_contr <- Income / householdsize_eq
logincome    <- ifelse(!is.na(Income_contr) & Income_contr > 0, log10(Income_contr), NA)
if (reproduce_original) logincome[pp == 385] <- 5.15                                   # rounded in DD3_MIN.sav
logincomecent2 <- logincome - 4.45

# BMI from height (feet, inches) and weight (pounds); a height of "60 feet 3 inches" is read as 6 ft 3
Height_1 <- num(raw$Height_1); Height_1[!is.na(Height_1) & Height_1 > 8] <- Height_1[!is.na(Height_1) & Height_1 > 8] / 10
Height_2 <- num(raw$Height_2)
Height_USE <- Height_1 * 12 + Height_2
Weight <- num(raw$Weight)
BMI <- Weight / Height_USE^2 * 703
if (reproduce_original) {
  BMI[pp %in% c(156, 197)] <- NA                                                      # missing in DD3_MIN.sav
} else BMI[!is.na(BMI) & (BMI < 12 | BMI > 80)] <- NA                                 # implausible values

# -------------------------------------------------------------------------------------
# 3. Exclusions
#    filter_out 2-10: exclusion decisions (pre-registered criteria) made by reading the answers:
#    incoherent essay, suspicion, inconsistent MCQ, not recruited via Prolific, not answering according to
#    the instructions, timed out, duplicate response; these are judgements and are listed per participant.
#    filter_MAD: filter_including_income_outliers = 1 and income usable and log10 personal income within
#    3 MAD of the median (MAD scaled by 1.4826; Leys et al., 2013; computed in the participants with
#    filter_including_income_outliers = 1 and income > 0).
# -------------------------------------------------------------------------------------
# pp 1: excluded for the essay (copied text, survey not finished)
manual_exclusion <- c(`1` = 2, `2` = 8, `7` = 8, `12` = 8, `21` = 2, `36` = 5, `38` = 8, `40` = 8, `47` = 4, `52` = 3, `66` = 2, `67` = 6, `85` = 6, `91` = 2, `140` = 5,
                      `142` = 5, `147` = 6, `151` = 6, `174` = 4, `182` = 7, `185` = 4, `191` = 8, `197` = 2, `210` = 8, `225` = 6,
                      `262` = 6, `281` = 6, `287` = 3, `319` = 6, `370` = 3, `380` = 3, `405` = 8, `406` = 8)
filter_out <- ifelse(as.character(pp) %in% names(manual_exclusion), manual_exclusion[as.character(pp)], 1)
filter_including_income_outliers <- ifelse(filter_out == 1, 1, 0)
ok_inc     <- filter_including_income_outliers == 1 & !is.na(logincome)
med        <- median(logincome[ok_inc]); mad_s <- mad(logincome[ok_inc])
filter_MAD <- ifelse(ok_inc & abs(logincome - med) <= 3 * mad_s, 1, 0)

# -------------------------------------------------------------------------------------
# 4. Assemble, label and save (same variable order, names and value labels as DD3_MIN.sav)
# -------------------------------------------------------------------------------------
lab <- function(x, labels) labelled(as.numeric(x), labels = labels)
hunger_labels <- setNames(1:10, c("Not at all hungry\n\n1", as.character(2:9), "Very hungry\n\n10"))

MIN <- data.frame(
  pp = pp,
  filter_out = lab(filter_out, c(`0` = 1, `bullshit text` = 2, suspicious = 3, inconsistent = 4, `not Prolific` = 5,
                                 `didn't answer accordingly` = 6, `timed out` = 7, `bullshit and inconsistent` = 8,
                                 `logincome outlier` = 9, `double response` = 10)),
  filter_including_income_outliers = filter_including_income_outliers, filter_MAD = filter_MAD,
  logincome = logincome, SubjSES_USE = SubjSES_USE,
  Condition = lab(Condition, c(poorer = 1, control = 2, richer = 3)),
  LN_DD_medium = log(DD_medium_k), LN_DD_large = log(DD_large_k), LN_DD_geomean = log(DD_geomean_k), LN_DD_small = log(DD_small_k),
  LN_FD_small = log(FD_small_k), LN_FD_medium = log(FD_medium_k), LN_FD_large = log(FD_large_k), LN_FD_geomean = log(FD_geomean_k),
  ordercent = ordercent, Income_contr = Income_contr, Duration__in_seconds_ = num(raw$Duration__in_seconds_),
  FD_medium_k = FD_medium_k, FD_large_k = FD_large_k, FD_geomean_k = FD_geomean_k,
  householdsize_eq = householdsize_eq, Height_USE = Height_USE, BMI = BMI,
  Gender = lab(num(raw$Gender), c(Male = 1, Female = 2, Other = 3)),
  Age = as.numeric(chr(raw$Age)),
  Hunger = lab(num(raw$Q89), hunger_labels),
  Height_1 = Height_1, Height_2 = Height_2, Weight = Weight,
  Ethnicity = lab(num(raw$Ethnicity), c(`White American` = 1, `African American` = 2, `Hispanic/Latino American` = 3, `Asian American` = 4, Other = 5)),
  Education = lab(num(raw$Education), c(`No formal qualifications` = 1, `Secondary school / GCSE` = 2, `College / A levels` = 3,
                                       `Undergraduate Degree (BA/Bsc/other)` = 4, `Graduate Degree (MA/MSc/MPhil/other)` = 5,
                                       `Doctorate Degree (PhD/MD/other)` = 6)),
  Income = Income,
  Time_Low_First_Click = num(raw$Time_Low_First_Click), Time_Low_Last_Click = num(raw$Time_Low_Last_Click),
  Time_Low_Page_Submit = num(raw$Time_Low_Page_Submit), Time_Low_Click_Count = num(raw$Time_Low_Click_Count),
  Time_control_First_Click = num(raw$Time_control_First_Click), Time_control_Last_Click = num(raw$Time_control_Last_Click),
  Time_control_Page_Submit = num(raw$Time_control_Page_Submit), Time_control_Click_Count = num(raw$Time_control_Click_Count),
  Time_High_First_Click = num(raw$Time_High_First_Click), Time_High_Last_Click = num(raw$Time_High_Last_Click),
  Time_High_Page_Submit = num(raw$Time_High_Page_Submit), Time_High_Click_Count = num(raw$Time_High_Click_Count),
  TimeDD_First_Click = num(raw$TimeDD_First_Click), TimeDD_Last_Click = num(raw$TimeDD_Last_Click),
  TimeDD_Page_Submit = num(raw$TimeDD_Page_Submit), TimeDD_Click_Count = num(raw$TimeDD_Click_Count),
  TimeFD_First_Click = num(raw$TimeFD_First_Click), TimeFD_Last_Click = num(raw$TimeFD_Last_Click),
  TimeFD_Page_Submit = num(raw$TimeFD_Page_Submit), TimeFD_Click_Count = num(raw$TimeFD_Click_Count),
  Qrel1 = lab(num(raw$Qrel1), c(Yes = 1, No = 2)),
  DD_small_k = DD_small_k, DD_medium_k = DD_medium_k, DD_large_k = DD_large_k, DD_geomean_k = DD_geomean_k, FD_small_k = FD_small_k,
  PoorVsRich = PoorVsRich, ControlVsPoororRich = ControlVsPoororRich, logincomecent2 = logincomecent2,
  check.names = FALSE, stringsAsFactors = FALSE)
MIN <- MIN[order(MIN$pp), ]

write_sav(MIN, "DD3_MIN_rebuilt.sav")
cat("Excluded on reading the answers:", sum(filter_including_income_outliers == 0), " | income 0 / outlier:",
    sum(filter_including_income_outliers == 1 & filter_MAD == 0), " | analysed N =", sum(filter_MAD == 1), "\n")
