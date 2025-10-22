
## -----------------------------------------------------------------------------
library(dplyr)
library(xtable)


## -----------------------------------------------------------------------------
NAFunc2 <- function(x) {
  # Count "" blanks in each column
  blanks <- sapply(x, function(col) sum(col == "", na.rm = TRUE))
  blanks_percent <- 100 * blanks / nrow(x)

  # Count NA in each column
  na_counts <- sapply(x, function(col) sum(is.na(col)))
  na_percent <- 100 * na_counts / nrow(x)

  cat("Blank string percentages:\n")
  for (i in names(blanks_percent)) {
    cat(sprintf("  %-20s : %5.2f%%\n", i, blanks_percent[[i]]))
  }

  cat("\nNA percentages:\n")
  for (i in names(na_percent)) {
    cat(sprintf("  %-20s : %5.2f%%\n", i, na_percent[[i]]))
  }

  invisible(list(blank_counts = blanks, na_counts = na_counts))
}

## -----------------------------------------------------------------------------

Data <- read.csv("../Data/TotalDataFinal.csv")
Data$party       <- as.character(Data$party)
Data$party.orig  <- as.character(Data$party.orig)
Data$LES.1.0    <- as.numeric(Data$LES.1.0)
Data$LES1Transform  <- as.numeric(Data$LES1Transform)
Data$HouseDist    <- as.character(Data$HouseDist)


#IcoTable 
table(Data$ico.status)
IcoTable <- table(Data$ico.status)
IcoTableDf <- as.data.frame(IcoTable)
print(xtable(IcoTableDf), include.rownames = FALSE)

#GwinnerTable
GwinnerTable <- table(Data$gwinner)
GwinnerTableDf <- as.data.frame(GwinnerTable)
print(xtable(GwinnerTableDf), include.rownames = FALSE)


table(Data$LES1Transform)
NAFunc2(Data) #56% of entries do not have an LES.
length(which(Data$gwinner == 1))/nrow(Data)
Data$LES1Transform <- Data$LES1Transform + 1
Data$LES1Transform <- ifelse(is.na(Data$LES1Transform), 0, Data$LES1Transform)

Data <- Data %>%
    mutate(ID = paste0(distcyc, "_", JoinName.x))

Data[duplicated(Data), ]
sum(duplicated(Data))
sum(duplicated(Data$ID))




## -----------------------------------------------------------------------------
# Start with the base data
Data <- Data %>%
  # Remove unwanted rows
  filter(!(ID == "1982_CA_5_burton phillip" & LES1Transform == 1)) %>%
  filter(!(ID == "2000_PA_9_shuster bud" & LES1Transform == 1)) %>%

  # Keep only these specific rows among potential duplicates
  filter(
    !(ID == "1996_TN_9_ford harold" & !(fec.cand.status == "C")),
    !(ID == "1988_NY_14_molinari guy" & Percent.vote.received.to.enter.this.Congress != 63),
    !(ID == "1998_GA_5_lewis john" & party != 100),
    !(ID == "2000_GA_5_lewis john" & party != 100),
    !(ID == "2012_NJ_10_payne donald" & LogDiff != 0),
    !(ID == "2014_NJ_10_payne donald" & LogDiff != 0),
    !(ID == "2016_NJ_10_payne donald" & LogDiff != 0),
    !(ID == "2006_IN_7_carson julia" & !(LES.Classic.Rank.within.Party == 244)),
    !(ID == "1980_WV_2_staggers harley" & ico.status != "O"),
    !(ID == "1996_CA_22_capps walter" & Percent.vote.received.to.enter.this.Congress != 48),
    !(ID == "2008_LA_7_cravins donald" & LogDiff != -0.9465579),
    !(ID == "1998_TN_9_ford harold" & fec.cand.status != "C")
  )




## -----------------------------------------------------------------------------



## -----------------------------------------------------------------------------
# Ensure outcome is binary numeric
Data$gwinner <- ifelse(Data$gwinner == "W", 1, 0)
Data$gwinner <- as.numeric(Data$gwinner)
# Make sure ico.status is a factor
Data$WinFactor <- as.factor(Data$gwinner)

Data$ico.status <- factor(Data$ico.status, levels = c("O", "C", "I")) 

Data$District <- substr(Data$distcyc, 6, nchar(Data$distcyc))
colnames(Data)




## -----------------------------------------------------------------------------
  DataHold <- Data %>%
    filter(gwinner == 1)

  DataHold$District <- substr(DataHold$distcyc, 6, nchar(DataHold$distcyc))
  
  DataHold <- DataHold %>% 
  group_by(District) %>% 
  arrange(District, ElectionYear.x, .by_group = TRUE)

  DataHold <- DataHold %>%
  group_by(District) %>%
  arrange(ElectionYear.x, .by_group = TRUE) %>%
  mutate(NextCandidate = lead(JoinName.x))

  DataHold$Transition <- ifelse(DataHold$JoinName.x == DataHold$NextCandidate, 1, 0)
   
  DataHold <- DataHold %>%
  mutate(ID = paste0(distcyc, "_", JoinName.x))
  

# Join this info back to main Data — only incumbents will get matches
  Data <- Data %>%
    left_join(DataHold %>% select(ID, NextCandidate, Transition), by = "ID") %>% 
    ungroup()

  Data <- Data %>%
  rename(District = District.x)



## -----------------------------------------------------------------------------
Data$Transition <- ifelse(Data$gwinner == 0 & is.na(Data$Transition), 0, Data$Transition)



## -----------------------------------------------------------------------------
Data <- Data %>%
  arrange(JoinName.x, ElectionYear.x) %>%
  group_by(JoinName.x) %>%
  mutate(
    tenure = lag(cumsum(gwinner)), default = 0) %>%
  ungroup()

Data$tenure <- ifelse(is.na(Data$tenure), 0, Data$tenure)

Data <- Data %>%
  mutate(CongressStatus = case_when(
    tenure == 0 ~ "Green",
    tenure == 1 ~ "Freshmen",
    tenure == 2 ~ "Sophomore",
    tenure == 3 ~ "Junior",
    TRUE        ~ "Senior"
  ))

Data$CongressStatus <- as.factor(Data$CongressStatus)

Data$state <- substr(Data$distcyc, 6,7)

NAFunc2(Data)




## -----------------------------------------------------------------------------
first_appearance <- Data %>%
  group_by(JoinName.x) %>%
  arrange(ElectionYear.x) %>%
  slice(1) %>%
  ungroup()

#Identify those who were incumbents at first appearance
first_incumbents <- first_appearance %>%
  filter(ico.status == "I") %>%
  pull(JoinName.x)

#Remove all rows for those candidates
Data <- Data %>%
  filter(!JoinName.x %in% first_incumbents)

#Verify that the process above worked
print(nrow(first_appearance))
length(unique(Data$JoinName.x))
nrow(Data)


## -----------------------------------------------------------------------------
Data <- Data %>%
  group_by(JoinName.x) %>%                # Group by candidate
  arrange(ElectionYear.x, .by_group = TRUE) %>%  # Ensure chronological order
  mutate(
    TotalWins = cumsum(gwinner)            # Cumulative sum of wins (1s)
  ) %>%
  ungroup()

Data$CareerTransition <- ifelse(Data$TotalWins - Data$tenure  == 1, 1, 0)



## -----------------------------------------------------------------------------
library(ggplot2)

# ---- Ico.status Plot ----

p_ico <- ggplot(IcoTableDf, aes(x = Var1, y = Freq)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(
       x = "Status",
       y = "Frequency") +
  theme_minimal()

ggsave("../Figures/IcoStatusBarplot.pdf",
       plot = p_ico,
       width = 7,
       height = 5)

# ---- Gwinner Plot ----

p_gwinner <- ggplot(GwinnerTableDf, aes(x = Var1, y = Freq)) +
  geom_bar(stat = "identity", fill = "tomato") +
  labs(
       x = "Win",
       y = "Frequency") +
  theme_minimal()

ggsave("../Figures/GwinnerBarplot.pdf",
       plot = p_gwinner,
       width = 7,
       height = 5)




DataStat <- Data
DataStat$CongressStatus <- factor(DataStat$CongressStatus, levels = c("Green", "Freshmen", "Sophomore", "Junior", "Senior"))


p_Status <- ggplot(DataStat, aes(x = CongressStatus)) +
  geom_bar(aes(y = after_stat(prop), group = 1), fill = "steelblue") +
  labs(x = "Congress Status", y = "Relative Frequency") +
  theme_minimal()

ggsave("../Figures/pStatus.pdf",
       plot = p_Status,
       width = 7,
       height = 5)

table(DataStat$CongressStatus)


LEShistogram <- ggplot(DataStat, aes(x = LES.1.0)) +
  geom_bar(aes(y = after_stat(prop), group = 1), fill = "steelblue") +
  labs(x = "Congress Status", y = "Relative Frequency") +
  theme_minimal()
ggsave("../Figures/LEShistogram.pdf",
       plot = LEShistogram,
       width = 7,
       height = 5)

LESTransformhistogram <- ggplot(DataStat, aes(x = LES1Transform)) +
geom_bar(aes(y = after_stat(prop), group = 1), fill = "steelblue") +
labs(x = "Congress Status", y = "Relative Frequency") +
theme_minimal()

ggsave("../Figures/LESTransformhistogram.pdf",
       plot = LESTransformhistogram,
       width = 7,
       height = 5)
## -----------------------------------------------------------------------------
#Run Initial Test Model
model_Oref <- glm(Transition ~ CongressStatus + party*district.pres.vs + LES1Transform + LogDiff - 1,
                  family = binomial(link = "logit"),
                  data = Data)

# View summary
summary(model_Oref)

# Odds ratios
exp(coef(model_Oref))

coefs <- coef(model_Oref)

# Compute log-odds for each status
logodds_G <- coefs["CongressStatusGreen"]
logodds_F <- coefs["CongressStatusFreshmen"]
logodds_Sophomore <- coefs["CongressStatusSophomore"]
logodds_Junior <- coefs["CongressStatusJunior"]
logodds_Senior <- coefs["CongressStatusSenior"]

# Convert to probabilities
p_G <- plogis(logodds_G)
p_O <- plogis(logodds_F)
p_Sophomore <- plogis(logodds_Sophomore)
p_Junior <- plogis(logodds_Junior)
p_Senior <- plogis(logodds_Senior)
# Print results
cat("P(win | Green) =", round(p_G, 4), "\n")
cat("P(win | Freshmen) =", round(p_O, 4), "\n")
cat("P(win | Sophomore) =", round(p_Sophomore, 4), "\n")
cat("P(win | Junior) =", round(p_Sophomore, 4), "\n")
cat("P(win | Senior) =", round(p_Senior, 4), "\n")


# Compose text lines
lines <- c(
  paste("P(win $\\mid$ Green) =", round(p_G, 4), "\\\\"),
  paste("P(win $\\mid$ Freshmen) =", round(p_O, 4), "\\\\"),
  paste("P(win $\\mid$ Sophomore) =", round(p_Sophomore, 4), "\\\\"),
  paste("P(win $\\mid$ Junior) =", round(p_Junior, 4), "\\\\"),
  paste("P(win $\\mid$ Senior) =", round(p_Senior, 4), "\\\\")
)



## -----------------------------------------------------------------------------
lines <- c(
  "\\begin{center}",
  "\\begin{tabular}{lr}",
  "\\toprule",
  "Congressional Status & Predicted Probability \\\\",
  "\\midrule",
  paste("Green &", round(p_G, 4), "\\\\"),
  paste("Freshmen &", round(p_O, 4), "\\\\"),
  paste("Sophomore &", round(p_Sophomore, 4), "\\\\"),
  paste("Junior &", round(p_Junior, 4), "\\\\"),
  paste("Senior &", round(p_Senior, 4), "\\\\"),
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{center}"
)

# Save to a TeX file using relative pathing
writeLines(lines, "../Tables/DBaseModelProbs_table.tex")

BaseModelSummary <- summary(model_Oref)
xt1 <- xtable(BaseModelSummary)

# Save to .tex
print(xt1, file = "../Tables/BaseModelSummary.tex")


summary_Oref <- summary(model_Oref)
coeff_table <- summary_Oref$coefficients

BaseModelTableOne <- xtable(coeff_table,
                            caption = "Logistic Regression Results",
                            label = "tab:glm_results")

print(BaseModelTableOne, 
      file = "../Tables/glmoutputxtable.tex",  # Use relative path as needed
      type = "latex",
      include.rownames = TRUE,
      caption.placement = "top")




## -----------------------------------------------------------------------------
RetireData <- Data %>%
  #filter(gwinner == 1) %>%
  select(JoinName.x, ElectionYear.x, CongressStatus, gwinner, District) %>%
  distinct()




## -----------------------------------------------------------------------------
PDeath <- 52/length(unique(Data$JoinName.x))


RetireData <- RetireData %>%
  mutate(
    Congress = floor(((ElectionYear.x - 1789) / 2) + 1)
  )

RetireData <- RetireData %>%
  arrange(JoinName.x, Congress) %>%
  group_by(JoinName.x) %>%
  mutate(
    CongressLag = lag(Congress),
    Gap = (Congress - CongressLag),
    LagYear = lag(ElectionYear.x),
    LagGwin = lag(gwinner)
  ) 

RetireData <- RetireData %>%
  mutate(
    CongressStatusNew = case_when(
      gwinner == 1 & CongressStatus == "Green" ~ "Freshmen",
      gwinner == 1 & CongressStatus == "Freshmen" ~ "Sophomore",
      gwinner == 1 & CongressStatus == "Sophomore" ~ "Junior",
      gwinner == 1 & CongressStatus == "Junior" ~ "Senior",
      gwinner == 1 & CongressStatus == "Senior" ~ "Senior",
      TRUE ~ CongressStatus)
  )

RetireData$CongressStatusNew <- ifelse(RetireData$gwinner == 0, "Lost", RetireData$CongressStatusNew)

GapData <- RetireData %>%
  filter(Gap > 1) #%>%
  #filter(LagGwin == 1)
  
TestRetire <- RetireData %>%
  filter(LagGwin == 1)

#Find everyone whos last election was a win
LastWins <- Data %>%
  group_by(JoinName.x) %>%
  arrange(desc(ElectionYear.x)) %>% 
  slice(1) %>% 
  filter(gwinner == 1)

#ProbReturn <- nrow(RetireData)/




## -----------------------------------------------------------------------------
# Candidates who retired and came back (have gap > 1)
GapData <- RetireData %>%
  filter(Gap > 1)

# Find last election per candidate
last_election <- Data %>%
  group_by(JoinName.x) %>%
  slice_max(ElectionYear.x) %>%
  ungroup()

#Candidates whose last election was a win
last_winners <- last_election %>%
  filter(gwinner == 1)

# Remove those who came back (have gap > 1)
retired_never_came_back <- last_winners %>%
  filter(!(JoinName.x %in% GapData$JoinName.x))


## -----------------------------------------------------------------------------
# Counts
total_retired_never_came_back <- n_distinct(retired_never_came_back$JoinName.x)


# Summary:
total_retired_and_came_back <- n_distinct(GapData$JoinName.x)
total_retired <- total_retired_and_came_back + total_retired_never_came_back

PComeback <- total_retired_and_came_back / total_retired

PStayRetired <- (total_retired_never_came_back / total_retired) - PDeath #Retired and did not come back

table(GapData$CongressStatusNew, useNA = "always")


PRToF <- mean(GapData$CongressStatusNew == "Freshmen") * PComeback
PRToSo <- mean(GapData$CongressStatusNew == "Sophomore") * PComeback
PRToJr <- mean(GapData$CongressStatusNew == "Junior") * PComeback
PRToSr <- mean(GapData$CongressStatusNew == "Senior") * PComeback
PRToL <- mean(GapData$CongressStatusNew == "Lost") * PComeback
PRToG <- mean(GapData$CongressStatusNew == "Green") * PComeback

## -----------------------------------------------------------------------------


# Add info on next election's result and status per candidate
Data <- Data %>%
  arrange(JoinName.x, ElectionYear.x)

# Add info on next election's result and status per candidate
Data <- Data %>%
  group_by(JoinName.x) %>%
  mutate(
    next_gwinner = lead(gwinner),
    next_CongressStatus = lead(CongressStatus)
  ) %>%
  ungroup()

#Keep only the elections where the candidate lost
LoseTransitions <- Data %>%
  filter(gwinner == 0)

#Define the transition outcome based on what happened next
LoseTransitions <- LoseTransitions %>%
  mutate(
    Transition = case_when(
      is.na(next_gwinner) ~ "Retire",                         # no next election retired
      next_gwinner == 1 ~ paste0("Win_to_", next_CongressStatus),  # next election win transition to that status
      next_gwinner == 0 ~ "Lose",                             # next election lost again
      TRUE ~ "Other"
    )
  )


## -----------------------------------------------------------------------------

LoseRunAgain <- LoseTransitions %>%
  filter(Transition != "Retire")

LoseRetire <- LoseTransitions %>%
  filter(Transition == "Retire")

LoseRunAgainWin <- LoseRunAgain %>%
  filter(next_gwinner == 1)

LoseRunAgainLoseAgain <- LoseRunAgain %>%
  filter(next_gwinner == 0)


# Transition probabilities from losing overall
PLoseRunAgain <- (nrow(LoseRunAgain) / nrow(LoseTransitions)) - PDeath
PLoseRetire <- nrow(LoseRetire) / nrow(LoseTransitions)

PLoseRunAgain + PLoseRetire + PDeath

PLose2Freshmen <- sum(LoseRunAgain$next_CongressStatus == "Freshmen") / nrow(LoseRunAgain)
PLose2Sophomore <- sum(LoseRunAgain$next_CongressStatus == "Sophomore") / nrow(LoseRunAgain)
PLose2Junior <- sum(LoseRunAgain$next_CongressStatus == "Junior") / nrow(LoseRunAgain)
PLose2Senior <- sum(LoseRunAgain$next_CongressStatus == "Senior") / nrow(LoseRunAgain)
PLose2Lose <- nrow(LoseRunAgainLoseAgain) / nrow(LoseRunAgain)



PL2L <- (PLoseRunAgain * PLose2Lose)
PL2F <- (PLoseRunAgain * PLose2Freshmen)  
PL2So <- (PLoseRunAgain * PLose2Sophomore) 
PL2Jr <- (PLoseRunAgain * PLose2Junior)
PL2Sr <- (PLoseRunAgain * PLose2Senior) 
PLoseRetire
PDeath
table(LoseRunAgain$next_CongressStatus)

totalPLose <- PLoseRetire + PDeath + (PL2L + PL2F + PL2So + PL2Jr + PL2Sr)
table(LoseRunAgain$next_CongressStatus, LoseRunAgain$next_gwinner)

## -----------------------------------------------------------------------------
# Update next_CongressStatus for winners
LoseRunAgainWin <- LoseRunAgainWin %>%
  mutate(
    next_CongressStatus = case_when(
      gwinner == 1 & CongressStatus == "Green" ~ "Freshmen",
      gwinner == 1 & CongressStatus == "Freshmen" ~ "Sophomore",
      gwinner == 1 & CongressStatus == "Sophomore" ~ "Junior",
      gwinner == 1 & CongressStatus == "Junior" ~ "Senior",
      gwinner == 1 & CongressStatus == "Senior" ~ "Senior",
      TRUE ~ CongressStatus
    )
  )

# Total winners after losing
n_winners <- nrow(LoseRunAgainWin)

# Compute transitions only if there were any winners
if (nrow(LoseRunAgain) > 0) {
  PLose2Green <- length(which((LoseRunAgainWin$next_CongressStatus == "Green"))) / nrow(LoseRunAgain)
  PLose2Freshmen <- length(which((LoseRunAgainWin$next_CongressStatus == "Freshmen"))) / nrow(LoseRunAgain)
  PLose2Sophomore <- length(which((LoseRunAgainWin$next_CongressStatus == "Sophomore") ))/ nrow(LoseRunAgain)
  PLose2Junior <- length(which((LoseRunAgainWin$next_CongressStatus == "Junior"))) / nrow(LoseRunAgain)
  PLose2Senior <- length(which((LoseRunAgainWin$next_CongressStatus == "Senior")))/ nrow(LoseRunAgain)
} else {
  PLose2Green <- PLose2Freshmen <- PLose2Sophomore <- PLose2Junior <- PLose2Senior <- NA
}
LoseRunAgainLoseAgain <- LoseRunAgain %>% 
  filter(next_gwinner == 0)

# Transition probabilities from losing overall
PLoseRunAgain <- nrow(LoseRunAgain) / nrow(LoseTransitions) - PDeath
PLoseRetire <- nrow(LoseRetire) / nrow(LoseTransitions)
PLose2Lose <- nrow(LoseRunAgainLoseAgain) / nrow(LoseRunAgain)

# Sum check
SumCheck <- PLoseRunAgain * (
  PLose2Lose +
  PLose2Green +
  PLose2Freshmen +
  PLose2Sophomore +
  PLose2Junior +
  PLose2Senior
) + PLoseRetire + PDeath

print(SumCheck)



## -----------------------------------------------------------------------------
PL2F <- PLose2Freshmen * PLoseRunAgain
PL2So <- PLose2Sophomore * PLoseRunAgain
PL2Jr <- PLose2Junior * PLoseRunAgain
PL2Sr <- PLose2Senior * PLoseRunAgain
PL2L <- PLose2Lose * PLoseRunAgain
PL2G <- PLose2Green * PLoseRunAgain
PLoseRetire
PDeath




## -----------------------------------------------------------------------------
# Rows where Freshmen won
# Filter group
FreshmenData <- Data %>% filter(CongressStatus == "Freshmen")

#Find retirees (last appearance win, never ran again)
last_appearance <- Data %>%
  group_by(JoinName.x) %>%
  arrange(desc(ElectionYear.x)) %>%
  slice(1) %>%
  ungroup()

retirees <- last_appearance %>%
  filter(CongressStatus == "Freshmen", gwinner == 1)

PFRetire <- nrow(retirees) / length(unique(FreshmenData$JoinName.x))


#Remaining who can run again
run_again_candidates <- FreshmenData %>%
  filter(!(JoinName.x %in% retirees$JoinName.x))  # exclude retirees

# Calculate P_win and P_lose among those who run again
P_win <- run_again_candidates %>%
  filter(gwinner == 1) %>%
  nrow() / nrow(run_again_candidates)

P_lose <- 1 - P_win

# Verify sum = 1
stopifnot(abs(PFRetire + PDeath + (P_win + P_lose) * (1 - PFRetire - PDeath) - 1) < 1e-6)
((PFRetire + PDeath)) + (1 - PFRetire - PDeath) * P_win + (1 - PFRetire - PDeath) * P_lose

PFWin <- (1 - PFRetire - PDeath) * P_win
PFLose <- (1 - PFRetire - PDeath) * P_lose


## -----------------------------------------------------------------------------
# Rows where Green won
#Filter group
GreenData <- Data %>% filter(CongressStatus == "Green")

GreenWin <- GreenData %>%
  filter(gwinner == 1) %>%
  nrow() / nrow(GreenData)

GreenLose <- GreenData %>%
  filter(gwinner == 0) %>%
  nrow() / nrow(GreenData)



GreenRetirees <- last_appearance %>%
  filter(CongressStatus == "Green", gwinner == 0)

P_retireGreen <- nrow(GreenRetirees) / length(unique(GreenData$JoinName.x))


#Remaining who can run again
GreenRunAgain <- GreenData %>%
  filter(!(JoinName.x %in% GreenRetirees$JoinName.x))  # exclude retirees

# Calculate P_win and P_lose among those who run again
PWinGreen <- GreenRunAgain %>%
  filter(gwinner == 1) %>%
  nrow() / nrow(GreenRunAgain)

PLoseGreen <- 1 - PWinGreen

# Verify sum = 1
print(((P_retireGreen + PDeath)) + ((1 - P_retireGreen - PDeath) * PWinGreen) + ((1 - P_retireGreen - PDeath) * PLoseGreen))




## -----------------------------------------------------------------------------
# Rows where Sophomore won
# Filter group
SophomoreData <- Data %>% filter(CongressStatus == "Sophomore")


SophomoreRetirees <- last_appearance %>%
  filter(CongressStatus == "Sophomore", gwinner == 1)

P_retireSophomore <- nrow(SophomoreRetirees) / length(unique(SophomoreData$JoinName.x))

# Remaining who can run again
SophomoreRunAgain <- SophomoreData %>%
  filter(!(JoinName.x %in% SophomoreRetirees$JoinName.x))  # exclude retirees

#  Calculate P_win and P_lose among those who run again
PWinSophomore <- SophomoreRunAgain %>%
  filter(gwinner == 1) %>%
  nrow() / nrow(SophomoreRunAgain)

PLoseSophomore <- 1 - PWinSophomore

# 6. Verify sum = 1
print(((P_retireSophomore + PDeath)) + (1 - P_retireSophomore - PDeath) * PWinSophomore + (1 - P_retireSophomore - PDeath) * PLoseSophomore)

PSophomoreRunWin <- (1 - P_retireSophomore - PDeath) * PWinSophomore
PSophomoreRunLose <- (1 - P_retireSophomore - PDeath) * PLoseSophomore
PSophomoreRetire <- P_retireSophomore

PSophomoreRunWin + PSophomoreRunLose + PSophomoreRetire + PDeath
#-------------------------------------------------------------------------------
# Rows where Junior won
# Filter group
JuniorData <- Data %>% filter(CongressStatus == "Junior")

# Find retirees 
last_appearance <- Data %>%
  group_by(JoinName.x) %>%
  arrange(desc(ElectionYear.x)) %>%
  slice(1) %>%
  ungroup()

retirees <- last_appearance %>%
  filter(CongressStatus == "Junior", gwinner == 1)

PJRetire <- nrow(retirees) / length(unique(JuniorData$JoinName.x))

# Remaining who can run again
run_again_candidates <- JuniorData %>%
  filter(!(JoinName.x %in% retirees$JoinName.x))  # exclude retirees

# Calculate P_win and P_lose among those who run again
P_win <- run_again_candidates %>%
  filter(gwinner == 1) %>%
  nrow() / nrow(run_again_candidates)

P_lose <- 1 - P_win

# Verify sum = 1
stopifnot(abs(PJRetire + PDeath + (P_win + P_lose) * (1 - PJRetire - PDeath) - 1) < 1e-6)
((PJRetire + PDeath)) + (1 - PJRetire - PDeath) * P_win + (1 - PJRetire - PDeath) * P_lose

PJWin <- (1 - PJRetire - PDeath) * P_win
PJLose <- (1 - PJRetire - PDeath) * P_lose

## -----------------------------------------------------------------------------
# From the full Senior dataset
SeniorData <- Data %>%
  filter(CongressStatus == "Senior")

# Identify retirees
last_appearance <- Data %>%
  group_by(JoinName.x) %>%
  arrange(desc(ElectionYear.x)) %>%
  slice(1) %>%
  ungroup()

SeniorRetirees <- last_appearance %>%
  filter(CongressStatus == "Senior", gwinner == 1)

PSeniorRetire <- nrow(SeniorRetirees)/nrow(SeniorData)
PSeniorRunAgain <- 1 - PSeniorRetire - PDeath


SeniorRunAgain <- SeniorData %>%
  filter(!(JoinName.x %in% SeniorRetirees$JoinName.x))

PWinGivenRun <- mean(SeniorRunAgain$gwinner)
PloseGivenRun <- 1- PWinGivenRun

PSeniorRunWin <- PSeniorRunAgain * PWinGivenRun
PSeniorRunLose <- PSeniorRunAgain * PloseGivenRun
 

sum_probs <- PSeniorRunWin + PSeniorRunLose + PSeniorRetire + PDeath
print(sum_probs)


## -----------------------------------------------------------------------------
TransitionMatrix <- matrix(0, ncol = 8, nrow = 8)
rownames(TransitionMatrix) = c("G", "F", "So", "Jr", "Sr", "L", "R", "D")
colnames(TransitionMatrix) = c("G", "F", "So", "Jr", "Sr", "L", "R", "D")

TransitionMatrix[1,2] <- GreenWin
TransitionMatrix[1,6] <- GreenLose


TransitionMatrix[2,3] <- PFWin
TransitionMatrix[2,6] <- PFLose
TransitionMatrix[2,7] <- PFRetire
TransitionMatrix[2,8] <- PDeath

TransitionMatrix[3,4] <- PSophomoreRunWin
TransitionMatrix[3,6] <- PSophomoreRunLose
TransitionMatrix[3,7] <- PSophomoreRetire
TransitionMatrix[3,8] <- PDeath

TransitionMatrix[4,5] <- PJWin
TransitionMatrix[4,6] <- PJLose
TransitionMatrix[4,7] <- PJRetire
TransitionMatrix[4,8] <- PDeath

TransitionMatrix[5,5] <- PSeniorRunWin
TransitionMatrix[5,6] <- PSeniorRunLose
TransitionMatrix[5,7] <- PSeniorRetire
TransitionMatrix[5,8] <- PDeath


TransitionMatrix[6,2] <- PLose2Freshmen  * PLoseRunAgain 
TransitionMatrix[6,3] <- PLose2Sophomore * PLoseRunAgain 
TransitionMatrix[6,4] <- PLose2Junior * PLoseRunAgain 
TransitionMatrix[6,5] <- PLose2Senior * PLoseRunAgain 
TransitionMatrix[6,6] <- PLose2Lose * PLoseRunAgain 
TransitionMatrix[6,7] <- PLoseRetire
TransitionMatrix[6,8] <- PDeath

TransitionMatrix[7,2] <- PRToF
TransitionMatrix[7,3] <- PRToSo
TransitionMatrix[7,4] <- PRToJr
TransitionMatrix[7,5] <- PRToSr
TransitionMatrix[7,6] <- PRToL
TransitionMatrix[7,7] <- PStayRetired
TransitionMatrix[7,8] <- PDeath

TransitionMatrix[8,8] <- 1



## -----------------------------------------------------------------------------
# Convert to data frame for xtable
transition_df <- as.data.frame(TransitionMatrix)

# Add row names as a new column
transition_df <- cbind(Status = rownames(TransitionMatrix), transition_df)

# Create xtable object
xtab <- xtable(transition_df,
               caption = "Transition Matrix of Congressional Status",
               label = "tab:transition_matrix",
               digits = 3)

# Save as .tex 
print(xtab,
      file = "../Tables/transition_matrix.tex", 
      type = "latex",
      include.rownames = FALSE,
      caption.placement = "top")


## -----------------------------------------------------------------------------
# Extract Q and R
Q <- TransitionMatrix[1:7, 1:7]
R_part <- TransitionMatrix[1:7, 8, drop=FALSE]

# Compute fundamental matrix
I <- diag(nrow(Q))
N <- solve(I - Q)

# Expected steps to absorption
stepsToAbsorption <- rowSums(N)
names(stepsToAbsorption) <- rownames(Q)
print(stepsToAbsorption)

# Absorption probabilities
B <- N %*% R_part
rownames(B) <- rownames(Q)
colnames(B) <- "ProbDeath"
print(B)

lines <- paste0(names(stepsToAbsorption), ": ", round(stepsToAbsorption, 2), " \\\\")

# Save to a relative .tex file
writeLines(lines, "../Tables/steps_to_absorption.tex")


## -----------------------------------------------------------------------------
from_state <- "G"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
GPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/GPlot.pdf", plot = GPlot, width = 7, height = 5)


## -----------------------------------------------------------------------------
from_state <- "F"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
FPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/FPlot.pdf", plot = FPlot, width = 7, height = 5)



## -----------------------------------------------------------------------------
from_state <- "So"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
SoPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/SoPlot.pdf", plot = SoPlot, width = 7, height = 5)

## -----------------------------------------------------------------------------
from_state <- "Jr"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
JrPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/JrPlot.pdf", plot = JrPlot, width = 7, height = 5)


## -----------------------------------------------------------------------------
from_state <- "Sr"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
SrPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/SrPlot.pdf", plot = SrPlot, width = 7, height = 5)



## -----------------------------------------------------------------------------
from_state <- "L"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
LPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/LPlot.pdf", plot = LPlot, width = 7, height = 5)



## -----------------------------------------------------------------------------
from_state <- "R"
row_probs <- data.frame(
  ToState = colnames(TransitionMatrix),
  Probability = TransitionMatrix[from_state, ]
)

row_probs$ToState <- factor(row_probs$ToState, levels = c("G", "F", "So", "Jr", "Sr", "L", "R", "D"))
# Plot histogram
RPlot <- ggplot(row_probs, aes(x = ToState, y = Probability, fill = ToState)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Next State",
       y = "Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

ggsave("../Figures/RPlot.pdf", plot = RPlot, width = 7, height = 5)

#-------------------------------------------------------------------------------
TransitionMatrix <- matrix(0, ncol = 7, nrow = 7)

TransitionMatrix <- matrix(c(
  0, 0.11758288, 0, 0, 0.88241712, 0, 0,
  0, 0, 0.765421256, 0, 0.13253708, 0.09645507, 0.005586592,
  0, 0, 0, 0.768006706, 0.07153491, 0.15487179, 0.005586592,
  0, 0, 0, 0.162049102, 0.06004865, 0.77231565, 0.005586592,
  0, 0.02014956, 0.001944255, 0.004065261, 0.16932697, 0.79892737, 0.005586592,
  0, 0.04713564, 0.006897899, 0.024717472, 0.31557888, 0.60008351, 0.005586592,
  0, 0, 0, 0, 0, 0, 1
), byrow=TRUE, nrow=7)

rownames(TransitionMatrix) = c("G", "F", "So", "Sr", "L", "R", "D")
colnames(TransitionMatrix) = c("G", "F", "So", "Sr", "L", "R", "D")


row_sums <- rowSums(TransitionMatrix)
print(row_sums)


#-----------------------------------------------------------------------------
set.seed(123)

simulate_career_matrix <- function() {
  state <- "G"
  steps <- 0
  
  while (state != "D") {
    steps <- steps + 1
    # Get the row corresponding to the current state
    probs <- TransitionMatrix[state, ]
    # Sample next state based on probabilities in that row
    state <- sample(names(probs), size = 1, prob = probs)
  }
  
  return(steps)
}

# Run many simulations
n_sim <- 10000
results <- replicate(n_sim, simulate_career_matrix())

cat("Estimated average career length (in elections):", mean(results), "\n")
cat("Median career length:", median(results), "\n")

# Save histogram to PDF
pdf("../Figures/CareerLegnth1.pdf", width = 7, height = 5)  # open PDF device
hist(results,
     breaks = 30,
     main = "Distribution of Political Career Lengths",
     xlab = "Number of elections",
     col = "steelblue")
dev.off()  # close device



## -----------------------------------------------------------------------------
set.seed(123)

# Function to simulate time to retirement for one candidate
simulate_time_to_retire <- function(TransitionMatrix, start_state = "G", retire_state = "R") {
  current_state <- start_state
  steps <- 0
  while(current_state != retire_state) {
    steps <- steps + 1
    current_row <- TransitionMatrix[current_state, ]
    next_state <- sample(names(current_row), size=1, prob=current_row)
    current_state <- next_state
    #break to avoid infinite loops
    if(current_state == "D") break
  }
  return(steps)
}

# Simulate candidates
n_sim <- 10000
times <- replicate(n_sim, simulate_time_to_retire(TransitionMatrix))

mean_time_to_retire <- mean(times)
message("Average time to retirement (in election cycles): ", mean_time_to_retire)
# Convert the simulation results to a data frame
times_df <- data.frame(steps = times)

# Plot with ggplot2
RetirementPlot <- ggplot(times_df, aes(x = steps)) +
  geom_histogram(aes(y = ..density..), bins = 20, fill = "#69b3a2", color = "black", alpha = 0.7) +
  labs(x = "Election Cycles to Retirement",
    y = "Density"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40")
  )

ggsave("../Figures/RetirementPlot.pdf", plot = RetirementPlot, width = 7, height = 5)


## -----------------------------------------------------------------------------
set.seed(123)

# Function to simulate time to retirement for one candidate
simulate_time_to_retire <- function(TransitionMatrix, start_state = "F", retire_state = "R") {
  current_state <- start_state
  steps <- 0
  while(current_state != retire_state) {
    steps <- steps + 1
    current_row <- TransitionMatrix[current_state, ]
    next_state <- sample(names(current_row), size=1, prob=current_row)
    current_state <- next_state
    #break to avoid infinite loops
    if(current_state == "D") break
  }
  return(steps)
}

# Simulate candidates
n_sim <- 10000
times <- replicate(n_sim, simulate_time_to_retire(TransitionMatrix))

mean_time_to_retire <- mean(times)
cat("Average time to retirement (in election cycles):", mean_time_to_retire, "\n")

# Convert the simulation results to a data frame
times_df <- data.frame(steps = times)

# Plot 
RetirementPlot2 <- ggplot(times_df, aes(x = steps)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, fill = "#69b3a2", color = "black", alpha = 0.7) +
  labs(
    x = "Election Cycles to Retirement",
    y = "Density"
  ) +
  theme_minimal(base_size = 15) +
  theme()

ggsave("../Figures/RetirementPlot2.pdf", plot = RetirementPlot2, width = 7, height = 5)


## -----------------------------------------------------------------------------


table(factor(replicate(n_sim, {
  state <- "G"
  steps <- 0
  while(state != "Sr" && state != "D") {
    steps <- steps + 1
    state <- sample(names(TransitionMatrix[state,]), size=1, prob=TransitionMatrix[state,])
  }
  state
}), levels = c("Sr", "D")))




## -----------------------------------------------------------------------------
Matrix2 <- TransitionMatrix
Matrix2[5,5] <- 1
Matrix2[5,4] <- 0
Matrix2[5,3] <- 0
Matrix2[5,2] <- 0
Matrix2[5,6] <- 0
Matrix2[5,7] <- 0


Matrix2[6,5] <- 1
Matrix2[6,4] <- 0
Matrix2[6,3] <- 0
Matrix2[6,2] <- 0
Matrix2[6,6] <- 0
Matrix2[6,7] <- 0





## -----------------------------------------------------------------------------
# Convert to data frame for xtable
Matrix2df <- as.data.frame(Matrix2)

# Add row names as a new column
Matrix2df <- cbind(Status = rownames(Matrix2), Matrix2df)

# Create xtable object
xtab2 <- xtable(transition_df,
               caption = "Transition Matrix of Congressional Status With One Exit",
               label = "tab:Restricted_matrix",
               digits = 3)

# Save as .tex 
print(xtab2,
      file = "../Tables/RestrictedMatrix.tex",  
      type = "latex",
      include.rownames = FALSE,
      caption.placement = "top")


## -----------------------------------------------------------------------------
# Extract Q and R
Q <- Matrix2[1:4, 1:4]
R_part <- Matrix2[1:4, 7, drop=FALSE]

# Compute fundamental matrix
I <- diag(nrow(Q))
N <- solve(I - Q)

# Expected steps to absorption
stepsToAbsorption <- rowSums(N)
names(stepsToAbsorption) <- rownames(Q)
print(stepsToAbsorption)

# Absorption probabilities
B <- N %*% R_part
rownames(B) <- rownames(Q)
colnames(B) <- "ProbDeath"
print(B)


## -----------------------------------------------------------------------------

## -----------------------------------------------------------------------------
# Original matrix
P_orig <- matrix(c(
  0, 0.11758288, 0, 0, 0.88241712, 0, 0,
  0, 0, 0.765421256, 0, 0.13253708, 0.09645507, 0.005586592,
  0, 0, 0, 0.768006706, 0.07153491, 0.15487179, 0.005586592,
  0, 0, 0, 0.162049102, 0.06004865, 0.77231565, 0.005586592,
  0, 0.02014956, 0.001944255, 0.004065261, 0.16932697, 0.79892737, 0.005586592,
  0, 0.04713564, 0.006897899, 0.024717472, 0.31557888, 0.60008351, 0.005586592,
  0, 0, 0, 0, 0, 0, 1
), byrow=TRUE, nrow=7)

states_orig <- c("G","F","So","Sr","L","R","D")
rownames(P_orig) <- states_orig
colnames(P_orig) <- states_orig

# Columns to collapse
absorbing_states <- c("L", "R", "D")

# Build new matrix
new_states <- c("G", "F", "So", "Sr", "Exit")
P_new <- matrix(0, nrow=length(new_states), ncol=length(new_states))
rownames(P_new) <- new_states
colnames(P_new) <- new_states

for (from_state in new_states) {
  if (from_state == "Exit") {
    # Exit is absorbing
    P_new["Exit", "Exit"] <- 1
  } else {
    # get original probs
    probs <- P_orig[from_state, ]
    
    # Sum exits
    exit_prob <- sum(probs[absorbing_states])
    
    # Assign transition probabilities
    for (to_state in new_states) {
      if (to_state == "Exit") {
        P_new[from_state, "Exit"] <- exit_prob
      } else {
        P_new[from_state, to_state] <- probs[to_state]
      }
    }
  }
}

print(P_new)




## -----------------------------------------------------------------------------
# Convert to data frame for xtable
Matrix3Df <- as.data.frame(P_new)

# Add row names as a new column
Matrix3Df <- cbind(Status = rownames(P_new), Matrix3Df)

# Create xtable object
xtab3 <- xtable(Matrix3Df,
               caption = "Transition Matrix of Congressional Status With One Exit",
               label = "tab:Restricted2_matrix",
               digits = 3)

# Save as .tex 
print(xtab3,
      file = "../Tables/RestrictedMatrix2.tex", 
      type = "latex",
      include.rownames = FALSE,
      caption.placement = "top")


## -----------------------------------------------------------------------------
set.seed(123)

# Define new collapsed matrix
P_new <- matrix(c(
  0, 0.7654213, 0, 0.2345787,
  0, 0, 0.7680067, 0.2319933,
  0, 0, 0.1620491, 0.8379509,
  0, 0, 0, 1
), byrow = TRUE, nrow = 4)

states <- c("F", "So", "Sr", "Exit")
rownames(P_new) <- states
colnames(P_new) <- states

absorbing_state <- "Exit"

# Function to simulate path
simulate_path <- function(P, start_state, max_steps = 100) {
  path <- character()
  current_state <- start_state
  path <- c(path, current_state)
  
  for (i in 1:max_steps) {
    current_index <- match(current_state, states)
    next_state <- sample(states, size = 1, prob = P[current_index, ])
    path <- c(path, next_state)
    
    if (next_state == absorbing_state) {
      break
    }
    current_state <- next_state
  }
  
  return(path)
}

# Simulate careers
n_sim <- 10000

results <- data.frame(
  Steps = integer()
)

for (i in 1:n_sim) {
  path <- simulate_path(P_new, start_state = "F")
  steps <- length(path) - 1  # exclude starting state
  results <- rbind(results, data.frame(Steps = steps))
}

# Summaries
avg_career <- mean(results$Steps)

cat("Average career length (steps):", round(avg_career, 2), "\n")

# Histogram
library(ggplot2)

MatrixTwoCareer2 <- ggplot(results, aes(x = Steps)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  theme_minimal() +
  labs(
       x = "Career Length (Steps)",
       y = "Count")

ggsave("../Figures/RestrictedMatrixCareer2.pdf", plot = MatrixTwoCareer2, width = 7, height = 5)


# Initialize an empty list to store coefficients
coef_list <- list()

for (i in 0:15) {
  TenureData <- Data[Data$tenure == i, ]
  
  model <- glm(Transition ~ LogDiff +
               LES1Transform + party * district.pres.vs + cand.gender, 
               data = TenureData)
  
  # Store coefficients
  coef_vector <- coef(model)
  coef_list[[as.character(i)]] <- coef_vector
  
  # Save LaTeX table
  tab <- xtable(summary(model)$coefficients,
                caption = paste0("Logistic Model for Tenure ", i))
  
  print(tab,
        file = paste0("../Tables/Model", i, ".tex"),
        type = "latex",
        include.rownames = TRUE,
        caption.placement = "top",
        floating = TRUE)
}

# Convert list of coefficient vectors into a data frame
coef_df <- do.call(rbind, coef_list)
coef_df <- as.data.frame(coef_df)
coef_df$tenure <- as.integer(rownames(coef_df))
rownames(coef_df) <- NULL

# Reorder so tenure is first column
coef_df <- coef_df[, c(ncol(coef_df), 1:(ncol(coef_df) - 1))]

# View or export the result
head(coef_df)

LogDiffPlot <- ggplot(coef_df, aes(x = tenure, y = LogDiff)) +
  geom_line(color = "#2c7fb8", linewidth = 0.9) +
  labs(
    x = "Tenure",
    y = "LES1T"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )
ggsave("../Figures/LogDiffPlot.pdf", plot = LogDiffPlot, height = 5, width = 7)


 LES1TransformPlot <- ggplot(coef_df, aes(x = tenure, y = LES1Transform)) +
  geom_line(color = "#2c7fb8", linewidth = 0.9) +
  labs(
    x = "Tenure",
    y = "LES1T"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )
ggsave("../Figures/LES1TransformPlot.pdf", plot = LES1TransformPlot, height = 5, width = 7)




TenurePlot <- ggplot(coef_df, aes(x = tenure, y = `(Intercept)`)) +
  geom_line(color = "#2c7fb8", linewidth = 0.9) +
  labs(
    x = "Tenure",
    y = "LES1T"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )
ggsave("../Figures/TenurePlot.pdf", plot = TenurePlot, height = 5, width = 7)
