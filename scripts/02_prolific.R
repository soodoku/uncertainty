# Load libs
library(tidyverse)
library(readr)
library(tidyr)
library(ggplot2)
library(knitr)
library(xtable)

# Load dat
uncert <- read_csv("data/prolific/Bot research_April 30, 2023_21.46.csv")

# Count one completed response per person. The earliest passing completion
# resolves repeat submissions without consulting outcomes or payment records.
passes <- uncert %>%
  filter(consent == "Yes", DistributionChannel == "anonymous", Finished == "True",
         attn == "Extremely interested,Very interested")
stopifnot(!anyNA(passes$PROLIFIC_PID))
fin_dat <- passes %>%
  arrange(EndDate, StartDate, ResponseId) %>%
  distinct(PROLIFIC_PID, .keep_all = TRUE)
stopifnot(nrow(passes) == 818, nrow(fin_dat) == 816)

## Recoding
## -----------

# Numeracy
fin_dat$num1c <- fin_dat$num1 == "45 miles"
fin_dat$num2c <- fin_dat$num2 == "500"
fin_dat$num3c <- fin_dat$num3 == "44"
fin_dat$num4c <- fin_dat$num4 == "$150"
fin_dat$num5c <- fin_dat$num5 == "$9000"
fin_dat$num6c <- fin_dat$num6 == "10"

fin_dat$numeracy <- with(fin_dat, rowMeans(cbind(num1c, num2c, num3c, num4c, num5c, num6c)))

num_mean_se = fin_dat %>%
  select(num1c:num6c) %>%
  gather() %>%
  group_by(key) %>%
  summarize(avg = mean(value), se = sqrt(avg*(1 - avg)/n()), low_ci = avg - 2*se, hi_ci = avg + 2*se)

num_mean_se$lab <- c("Train", "Dice", "Father-Son", "Sofa Sale", "Car", "Lottery")

kable(num_mean_se[, c("lab", "avg")])

ggplot(num_mean_se, 
       aes(x=lab, y=avg)) + 
  geom_point(aes(x=lab, y=avg), color = "#aaccff") + 
  geom_errorbar(aes(ymin=low_ci, ymax=hi_ci), width = 0, colour="#0099ff", alpha = .5) + 
  theme_bw() +
  xlab("") + 
  ylab("Proportion Correct") + 
  theme(panel.grid.major = element_line(color="#e1e1e1",  linetype = "dotted"),
        panel.grid.minor = element_blank(),
        legend.position  ="bottom",
        legend.key      = element_blank(),
        legend.key.width = unit(1, "cm"),
        axis.title   = element_text(size = 10, color = "#555555"),
        axis.text    = element_text(size = 10, color = "#555555"),
        axis.ticks.y = element_blank(),
        axis.title.x = element_text(vjust = -1, margin = margin(10, 0, 0, 0)),
        axis.title.y = element_text(vjust = 1),
        axis.ticks   = element_line(color = "#e3e3e3", linewidth = .2),
        plot.margin = unit(c(.2, .5, 1, .2), "cm")) + 
coord_flip()
ggsave("figs/prolific_numeracy.png")
ggsave("figs/prolific_numeracy.pdf")

# Uncertainty qs. --- proportion choosing cash

### Analysis

# Only the April 30 wave has a question tag. Each person answered all four.
fin_dat <- fin_dat %>% filter(startsWith(StartDate, "2023-04-30"))
stopifnot(nrow(fin_dat) == 796, !anyNA(fin_dat$uncertainty_exp))
paired <- with(fin_dat, (uncertain_choice == "$25 in cash") -
                 (certain_choice == "$25 in cash"))
stopifnot(sum(paired == 1) == 127, sum(paired == -1) == 44)
print(c(gap = mean(paired), se = sd(paired) / sqrt(length(paired))))
print(tapply(paired, fin_dat$uncertainty_exp, mean))
print(colSums(select(fin_dat, certain_choice, uncertain_choice,
                     gigerenzer_choice, ariely_choice) == "$25 in cash"))
fin_dat <- fin_dat %>% 
  mutate(sure_choice = case_when(
    uncertainty_exp == "ariely_choice" ~ ariely_choice == "$25 in cash",
    uncertainty_exp == "gigerenzer_choice" ~ gigerenzer_choice == "$25 in cash",
    uncertainty_exp == "certain_choice" ~ certain_choice == "$25 in cash",
    uncertainty_exp == "uncertain_choice" ~ uncertain_choice == "$25 in cash"
  ))

fin_dat <- fin_dat %>% 
  mutate(uncertainty_exp = recode(uncertainty_exp,
                       "ariely_choice" = "Decoy",
                       "gigerenzer_choice" = "Natural Frequency",
                       "certain_choice" = "Certain choice",
                       "uncertain_choice" = "Uncertain choice"))

### Analysis
prolific_exp1 <- fin_dat %>%
  filter(!is.na(uncertainty_exp)) %>%
  group_by(uncertainty_exp) %>%
  summarise(count = n(), cash = sum(sure_choice), mean = mean(sure_choice),
            se = sd(sure_choice)/sqrt(n()),
            lower = mean - qt(0.975, df = length(sure_choice)-1) * se,
            upper = mean + qt(0.975, df = length(sure_choice)-1) * se)

stopifnot(identical(prolific_exp1$count, c(202L, 193L, 201L, 200L)),
          identical(prolific_exp1$cash, c(48L, 65L, 41L, 79L)))
latex_prolific_exp1 <- xtable(prolific_exp1, caption = "Means and SEs from Experiment 1", label = "table:prolific_means")
writeLines(trimws(capture.output(print(latex_prolific_exp1, include.rownames = FALSE, caption.placement = "top", comment = FALSE)), which = "right"), "tabs/prolific_exp1.tex")

# Create the ggplot
ggplot(prolific_exp1, aes(x = mean, y = uncertainty_exp, xmin = lower, xmax = upper)) +
  geom_point(size = 2, color = "#aaccff") +
  geom_errorbar(width = 0, colour="#0099ff", alpha = .5) +
  labs(x = "Proportion Choosing $25 in Cash", y = "") +
  #geom_text(aes(label = cond), hjust = 0.5, vjust = -0.75, color = "black", size = 3) + 
  geom_text(aes(label = paste(gsub("^0+", "",round(mean, 2)), "\n(",gsub("^0+", "",round(se, 2)),")")),
            hjust = -0.1, vjust = 1.5, color = "black", size = 3) +
  theme_bw() + 
  theme(panel.grid.major = element_line(color="#e1e1e1",  linetype = "dotted"),
        panel.grid.minor = element_blank(),
        legend.position  ="bottom",
        legend.key      = element_blank(),
        legend.key.width = unit(1, "cm"),
        axis.title   = element_text(size = 10, color = "#555555"),
        axis.text    = element_text(size = 10, color = "#555555"),
        axis.ticks.y = element_blank(),
        axis.title.x = element_text(vjust = -1, margin = margin(10, 0, 0, 0)),
        axis.title.y = element_text(vjust = 1),
        axis.ticks   = element_line(color = "#e3e3e3", linewidth = .2),
        plot.margin = unit(c(.2, .5, 1, .2), "cm"))
ggsave("figs/prolific_exp1.png")
ggsave("figs/prolific_exp1.pdf")

#### Let's look at numeracy
fin_dat %>%
  group_by(uncertainty_exp, numeracy > .7) %>%
  summarise(mean(sure_choice))

### Bonus
fin_dat <- fin_dat %>% 
  mutate(sure_choice_bonus = case_when(
    bonus == "certain" ~ bonus_certain == "$0.25 in cash",
    bonus == "pre" ~ bonus_with_pre_ev == "$0.25 in cash",
    bonus == "uncertain" ~ bonus_uncertain == "$0.25 in cash",
  ))

### Analysis

fin_dat <- fin_dat %>% 
  mutate(bonus = recode(bonus,
                                "pre" = "Ask (Bonus)",
                                "certain" = "Certain choice (Bonus)",
                                "uncertain" = "Uncertain choice (Bonus)"))

prolific_exp2 <- fin_dat %>%
  filter(!is.na(sure_choice_bonus)) %>%
  group_by(bonus) %>%
  summarise(count = n(), cash = sum(sure_choice_bonus), mean = mean(sure_choice_bonus),
            se = sd(sure_choice_bonus, na.rm = T)/sqrt(n()),
            lower = mean - qt(0.975, df = length(sure_choice_bonus)-1) * se,
            upper = mean + qt(0.975, df = length(sure_choice_bonus)-1) * se)

stopifnot(identical(prolific_exp2$count, c(282L, 251L, 262L)),
          identical(prolific_exp2$cash, c(151L, 161L, 127L)))
latex_prolific_exp2 <- xtable(prolific_exp2, caption = "Means and SEs from Experiment 2", label = "table:prolific_bonus")
writeLines(trimws(capture.output(print(latex_prolific_exp2, include.rownames = FALSE, caption.placement = "top", comment = FALSE)), which = "right"), "tabs/prolific_exp2.tex")

# Create the ggplot
ggplot(prolific_exp2, aes(x = mean, y = bonus, xmin = lower, xmax = upper)) +
  geom_point(size = 2, color = "#aaccff") +
  geom_errorbar(width = 0, colour="#0099ff", alpha = .5) +
  labs(x = "Proportion Choosing $0.25 in Cash", y = "") +
  #geom_text(aes(label = cond), hjust = 0.5, vjust = -0.75, color = "black", size = 3) + 
  geom_text(aes(label = paste(gsub("^0+", "",round(mean, 2)), "\n(",gsub("^0+", "",round(se, 2)),")")),
            hjust = -0.1, vjust = 1.5, color = "black", size = 3) +
  theme_bw() + 
  theme(panel.grid.major = element_line(color="#e1e1e1",  linetype = "dotted"),
        panel.grid.minor = element_blank(),
        legend.position  ="bottom",
        legend.key      = element_blank(),
        legend.key.width = unit(1, "cm"),
        axis.title   = element_text(size = 10, color = "#555555"),
        axis.text    = element_text(size = 10, color = "#555555"),
        axis.ticks.y = element_blank(),
        axis.title.x = element_text(vjust = -1, margin = margin(10, 0, 0, 0)),
        axis.title.y = element_text(vjust = 1),
        axis.ticks   = element_line(color = "#e3e3e3", linewidth = .2),
        plot.margin = unit(c(.2, .5, 1, .2), "cm"))
ggsave("figs/prolific_exp2.png")
ggsave("figs/prolific_exp2.pdf")

## Regressions
summary(lm(sure_choice ~ uncertainty_exp + bonus + numeracy, data = fin_dat))
summary(lm(sure_choice ~ uncertainty_exp*numeracy, data = fin_dat))
summary(lm(sure_choice_bonus ~ bonus + numeracy, data = fin_dat))

### Long form
exp_1 <- fin_dat %>%
  select(sure_choice, uncertainty_exp, ResponseId, numeracy)

exp_2 <- fin_dat %>%
  select(sure_choice_bonus, bonus, ResponseId, numeracy) %>%
  rename(sure_choice = sure_choice_bonus, uncertainty_exp = bonus)

ldat <- bind_rows(exp_1, exp_2)
# 1. certain_choice_or_not ~ condition_ids [6 dummies] + clustered_se_by_respondent
library(lme4)
summary(lmer(sure_choice ~ uncertainty_exp + numeracy + (1|ResponseId), data = ldat))

# Recode to 5 dummies, combining certain and a variable for bonus

ldat <- ldat %>%
  mutate(bonus_or_not = case_when(
    uncertainty_exp == 'Certain choice' ~ 0,
    uncertainty_exp == 'Natural Frequency' ~ 0,
    uncertainty_exp == 'Decoy' ~ 0,
    uncertainty_exp == 'Uncertain choice' ~ 0,
    uncertainty_exp == 'Certain choice (Bonus)' ~ 1,
    uncertainty_exp == 'Ask (Bonus)' ~ 1,
    uncertainty_exp == 'Uncertain choice (Bonus)' ~ 1
))

ldat <- ldat %>%
  mutate(treat_five = case_when(
    uncertainty_exp == 'Certain choice' ~ 'Certain choice',
    uncertainty_exp == 'Natural Frequency' ~ 'Natural Frequency',
    uncertainty_exp == 'Decoy' ~ 'Decoy',
    uncertainty_exp == 'Uncertain choice' ~ 'Uncertain choice',
    uncertainty_exp == 'Certain choice (Bonus)' ~ 'Certain choice',
    uncertainty_exp == 'Ask (Bonus)' ~ 'Ask',
    uncertainty_exp == 'Uncertain choice (Bonus)' ~ 'Uncertain choice'
  )) %>%
  mutate(treat_five = fct_relevel(treat_five, "Certain choice"))

summary(lmer(sure_choice ~ treat_five*numeracy + (1|ResponseId), data = ldat))
# Only the fixed card and lottery appear in both tasks.
shared <- filter(ldat, treat_five %in% c("Certain choice", "Uncertain choice"))
summary(lmer(sure_choice ~ treat_five*bonus_or_not*numeracy + (1|ResponseId), data = shared))

# Let's do transitions
small_dat <- fin_dat %>%
  filter(uncertainty_exp == 'Uncertain choice' & bonus == 'Uncertain choice (Bonus)')
table(small_dat$sure_choice, small_dat$sure_choice_bonus)

# Add Lucid Data
# Funny Simpson's Effect Thing Going on
big_dat <- rbind(ldat[, c("sure_choice", "ResponseId", "uncertainty_exp", "numeracy")],
                 filter(lucid_dat, uncertainty_exp != "direct")) %>%
  mutate(uncertainty_exp = relevel(as.factor(uncertainty_exp), ref = "Certain choice"))
summary(lmer(sure_choice ~ uncertainty_exp + (1|ResponseId), data = big_dat))

