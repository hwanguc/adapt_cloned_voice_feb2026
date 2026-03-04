### Author:  Patti Adank 
### Date: 14 October 2025
### This script contains GLMM models for analysing the speech intelligibility data.
### Experiment is replaced by Experiment 2 so only exp3 is relevant.

# Load packages 

library(dplyr)
library(lme4)
library(ggplot2)

# -------------------------------
# Load data
# -------------------------------
setwd("/Volumes/PATTI8/projects/Voice/IntelliClone/data/experiment 3/") # Update to your path
dat_exp3 <- read.csv(file.choose())

# -------------------------------
# Step 1: Ensure correct variable types
# -------------------------------
dat_exp3$Participant <- as.factor(dat_exp3$Participant.Public.ID)
dat_exp3$Type <- as.factor(dat_exp3$Type)
dat_exp3$Voice <- as.factor(dat_exp3$Voice)
dat_exp3$Order <- as.factor(dat_exp3$Order)

# -------------------------------
# Step 2: Scale numeric predictors
# -------------------------------
dat_exp3$Trial.Order <- scale(dat_exp3$Trial)  # scale 1-40
dat_exp3$Words.Correct <- dat_exp3$IndividualWordsCorrect
dat_exp3$All.Words <- 5  # max keywords per sentence

# -------------------------------
# Step 3: Fit full saturated GLMM
# -------------------------------
m_exp3_full <- glmer(
  cbind(Words.Correct, All.Words - Words.Correct) ~ Type * Trial.Order * Order +
    (1 + Type + Trial.Order | Participant) +
    (1 + Type | Voice) +
    (1 | Sentence),
  data = dat_exp3,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 6e6))
)

summary(m_exp3_full)

# -------------------------------
# Step 4: Fit reduced models for each fixed effect / interaction
# -------------------------------
# Main effects
m_full_no_type <- update(m_exp3_full, . ~ . - Type)
m_full_no_trial <- update(m_exp3_full, . ~ . - Trial.Order)
m_full_no_order <- update(m_exp3_full, . ~ . - Order)

# Two-way interactions
m_full_no_type_trial <- update(m_exp3_full, . ~ . - Type:Trial.Order)
m_full_no_type_order <- update(m_exp3_full, . ~ . - Type:Order)
m_full_no_trial_order <- update(m_exp3_full, . ~ . - Trial.Order:Order)

# Three-way interaction
m_full_no_3way <- update(m_exp3_full, . ~ . - Type:Trial.Order:Order)

# -------------------------------
# Step 5: Compute ΔBIC
# -------------------------------
delta_bic <- function(full_model, reduced_model) {
  bic_full <- BIC(full_model)
  bic_red <- BIC(reduced_model)
  bic_red - bic_full
}

bic_type <- delta_bic(m_exp3_full, m_full_no_type)
bic_trial <- delta_bic(m_exp3_full, m_full_no_trial)
bic_order <- delta_bic(m_exp3_full, m_full_no_order)
bic_type_trial <- delta_bic(m_exp3_full, m_full_no_type_trial)
bic_type_order <- delta_bic(m_exp3_full, m_full_no_type_order)
bic_trial_order <- delta_bic(m_exp3_full, m_full_no_trial_order)
bic_3way <- delta_bic(m_exp3_full, m_full_no_3way)

cat("ΔBIC for Type:", bic_type, "\n")
cat("ΔBIC for Trial.Order:", bic_trial, "\n")
cat("ΔBIC for Order:", bic_order, "\n")
cat("ΔBIC for Type × Trial.Order:", bic_type_trial, "\n")
cat("ΔBIC for Type × Order:", bic_type_order, "\n")
cat("ΔBIC for Trial.Order × Order:", bic_trial_order, "\n")
cat("ΔBIC for Three-way interaction:", bic_3way, "\n")

# -------------------------------
# Step 6: Compute likelihood ratio tests (chi-squared) for fixed effects
# -------------------------------
lrt_chisq <- function(full_model, reduced_model) {
  anova(reduced_model, full_model, test = "Chisq")
}

chi_type <- lrt_chisq(m_exp3_full, m_full_no_type)
chi_trial <- lrt_chisq(m_exp3_full, m_full_no_trial)
chi_order <- lrt_chisq(m_exp3_full, m_full_no_order)
chi_type_trial <- lrt_chisq(m_exp3_full, m_full_no_type_trial)
chi_type_order <- lrt_chisq(m_exp3_full, m_full_no_type_order)
chi_trial_order <- lrt_chisq(m_exp3_full, m_full_no_trial_order)
chi_3way <- lrt_chisq(m_exp3_full, m_full_no_3way)

# Print LRT results
chi_type
chi_trial
chi_order
chi_type_trial
chi_type_order
chi_trial_order
chi_3way

# -------------------------------
# Step 7: Prepare table-ready output
# -------------------------------
results_table <- data.frame(
  Predictor = c("Type", "Trial.Order", "Order",
                "Type × Trial.Order", "Type × Order", "Trial.Order × Order",
                "Type × Trial.Order × Order"),
  df = rep(1,7),
  DeltaBIC = c(bic_type, bic_trial, bic_order, bic_type_trial, bic_type_order, bic_trial_order, bic_3way)
)

results_table


# PLOTTING
# boxplot for order and type 

library(Rmisc)
intel_aggregated_exp3 <- summarySE(dat_exp3, measurevar="Accuracy", groupvars=c("Participant","Type","Order"))
intel_aggregated_exp3_agg <- summarySE(intel_aggregated_exp3, measurevar="Accuracy", groupvars=c("Type","Order"))
detach("package:Rmisc", unload=TRUE)

library(Rmisc)
intel_aggregated_exp3_nopar <- summarySE(dat_exp3, measurevar="Accuracy", groupvars=c("Type","Order"))
detach("package:Rmisc", unload=TRUE)

intel_aggregated_exp3$Accuracy <- intel_aggregated_exp3$Accuracy

# Create the plot with updated font sizes
plot_speech_accuracy_exp3 <- ggplot(intel_aggregated_exp3, aes(x = Order, y = Accuracy, fill = Type)) +
  geom_boxplot(outlier.shape = NA) +
  stat_summary(aes(group = Type, fill = Type), fun = "mean", geom = "point", shape = 23, size = 3, fill = "grey", position = position_dodge(0.75)) +
  geom_point(aes(fill = Type, group = Type), size = 2, shape = 21, position = position_jitterdodge(jitter.width = 0.25), alpha = 0.5) +
  scale_y_continuous(breaks = seq(25, 100, by = 25)) +
  scale_fill_manual(name = "Type", values = c("#E69F00", "#56B4E9")) +
  coord_cartesian(ylim = c(25, 100)) +
  labs(x = "Order", y = "Proportion correct") +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    axis.text = element_text(size = 13),
    strip.text.x = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12)
  )

# Display the plot
print(plot_speech_accuracy_exp3)

# Save the plot with a white background
ggsave("speech_accuracy_exp3_boxplot.png", plot = plot_speech_accuracy_exp3,
       width = 8, height = 6, dpi = 300, bg = "white")


# Line plot for trial, order and type 


# 1. Prepare the data with 1-80 trial progression
# Create a combined dataset with the correct trial structure

# For Order 1: Human (1-40) -> Clone (41-80)
order1_data <- dat_exp3 %>%
  filter(Order == "1") %>%
  mutate(
    Trial.Number = ifelse(Type == "human", Trial, Trial + 40),
    Block = ifelse(Trial.Number <= 40, "First 40 (Human)", "Last 40 (Clone)"),
    Block = factor(Block, levels = c("First 40 (Human)", "Last 40 (Clone)"))
  )

# For Order 2: Clone (1-40) -> Human (41-80)
order2_data <- dat_exp3 %>%
  filter(Order == "2") %>%
  mutate(
    Trial.Number = ifelse(Type == "clone", Trial, Trial + 40),
    Block = ifelse(Trial.Number <= 40, "First 40 (Clone)", "Last 40 (Human)"),
    Block = factor(Block, levels = c("First 40 (Clone)", "Last 40 (Human)"))
  )

# Combine both orders
combined_data <- bind_rows(order1_data, order2_data)

# 2. Calculate ACTUAL trial-level means for 1-80 progression
actual_means_80 <- combined_data %>%
  mutate(Accuracy = Words.Correct / All.Words) %>%
  filter(!is.na(Accuracy), Accuracy >= 0, Accuracy <= 1) %>%
  group_by(Trial.Number, Type, Order, Block) %>%
  summarise(
    Actual_Mean = mean(Accuracy, na.rm = TRUE),
    Actual_SE = sd(Accuracy, na.rm = TRUE) / sqrt(n()),
    N = n(),
    .groups = 'drop'
  )

# 3. Get MODEL predictions for 1-80 progression
# We need to create proper Trial.Order values for prediction

# First, let's understand the scaling of Trial.Order
trial_mean <- attr(dat_exp3$Trial.Order, "scaled:center")
trial_sd <- attr(dat_exp3$Trial.Order, "scaled:scale")

# Create prediction data for Order 1
pred_order1 <- expand.grid(
  Trial = 1:40,  # Within-block trials
  Type = c("human", "clone"),
  Order = "1"
) %>%
  mutate(
    # Create Trial.Number (1-80)
    Trial.Number = ifelse(Type == "human", Trial, Trial + 40),
    # Create proper Trial.Order for prediction (scaled from original Trial)
    Trial.Order = (Trial - trial_mean) / trial_sd,
    Block = ifelse(Trial.Number <= 40, "First 40 (Human)", "Last 40 (Clone)")
  )

# Create prediction data for Order 2
pred_order2 <- expand.grid(
  Trial = 1:40,  # Within-block trials
  Type = c("clone", "human"),
  Order = "2"
) %>%
  mutate(
    # Create Trial.Number (1-80)
    Trial.Number = ifelse(Type == "clone", Trial, Trial + 40),
    # Create proper Trial.Order for prediction (scaled from original Trial)
    Trial.Order = (Trial - trial_mean) / trial_sd,
    Block = ifelse(Trial.Number <= 40, "First 40 (Clone)", "Last 40 (Human)")
  )

# Combine predictions
pred_data_80 <- bind_rows(pred_order1, pred_order2)

# Get model predictions
pred_data_80$Predicted <- predict(m_exp3_full,
                                  newdata = pred_data_80,
                                  type = "response",
                                  re.form = NA,
                                  allow.new.levels = TRUE)

# 4. CREATE THE 80-TRIAL PROGRESSION PLOT
ggplot() +
  # FIRST: Plot RAW DATA with error bars
  geom_pointrange(data = actual_means_80,
                  aes(x = Trial.Number,
                      y = Actual_Mean,
                      ymin = Actual_Mean - Actual_SE,
                      ymax = Actual_Mean + Actual_SE,
                      color = Type),
                  size = 0.2,
                  fatten = 1.5,
                  position = position_dodge(width = 1)) +
  
  # SECOND: Plot MODEL PREDICTIONS as lines
  geom_line(data = pred_data_80,
            aes(x = Trial.Number,
                y = Predicted,
                color = Type,
                group = interaction(Type, Order)),
            linewidth = 1.2) +
  
  # Add SE shading around model predictions
  geom_ribbon(data = pred_data_80,
              aes(x = Trial.Number,
                  y = Predicted,
                  ymin = Predicted * 0.95,
                  ymax = Predicted * 1.05,
                  fill = Type,
                  group = interaction(Type, Order)),
              alpha = 0.15,
              color = NA) +
  
  # Facet by Order (top and bottom panels)
  facet_wrap(~ Order,
             ncol = 1,
             labeller = labeller(Order = c("1" = "Order 1: Human → Clone",
                                          "2" = "Order 2: Clone → Human"))) +
  
  # Add vertical line at trial 40 to show the switch
  geom_vline(xintercept = 40.5, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  
  # Add block labels
  geom_text(data = data.frame(Order = c("1", "2"),
                              x = c(20, 20),
                              y = 1.02,
                              label = c("  ", " ")),
                            #label = c("Clone Trials", "Human Trials"))
            aes(x = x, y = y, label = label),
            size = 3.5, color = "gray40") +
  
  geom_text(data = data.frame(Order = c("1", "2"),
                              x = c(60, 60),
                              y = 1.02,
                              label = c(" ", " ")),
                              #label = c("Clone Trials", "Human Trials")),
            aes(x = x, y = y, label = label),
            size = 3.5, color = "gray40") +
  
  # Customize axes
  scale_x_continuous(breaks = seq(0, 80, 10),
                     limits = c(1, 80),
                     name = "Trial") +
  
  scale_y_continuous(breaks = seq(0.20, 1, 0.1),
                     limits = c(0.25, 1.05),  # Slight extension for labels
                     labels = scales::percent_format(accuracy = 1),
                     name = "Accuracy") +
  
  # Labels
  labs(
    color = "Type",
    fill = "Type"
  ) +
  
  # Theme
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "gray90", color = NA),
    strip.text = element_text(face = "bold", size = 11),
    panel.spacing = unit(1, "lines")  # Space between panels
  ) +
  
  # Colors
  scale_color_manual(values = c("clone" = "#E69F00", 
                                "human" = "#56B4E9"),
                     labels = c("Clone" = "clone", 
                                "Human" = "human")) +
  scale_fill_manual(values = c("clone" = "#E69F00", 
                               "human" = "#56B4E9"),
                    labels = c("clone" = "clone", 
                               "human" = "human"),
                    guide = "none")



### 2AFC responses:

#### aggregated data:


dat_exp3_abx <- read.csv("2AFC_final.csv")


#### Generate the true label
dat_exp3_abx <- dat_exp3_abx %>%
  mutate(VoiceType = case_when(
    Response == "First" & Correct == 1 ~ audio1,
    Response == "First" & Correct == 0 ~ audio2,
    Response == "Second" & Correct == 1 ~ audio1,
    Response == "Second" & Correct == 0 ~ audio2
  ))

dat_exp3_abx$voice<-substr(dat_exp3_abx$VoiceType, 1, 8)
dat_exp3_abx$voice<-as.factor(dat_exp3_abx$voice)

library(Rmisc)
dat_exp3_abx_agg<-summarySE(dat_exp3_abx, measurevar="Correct", groupvars=c("Participant.Public.ID"))
detach("package:Rmisc", unload=TRUE)

#### model config:

m_exp3_2afc_1 <- glmer(Correct~1+(1|Participant.Public.ID)+(1|voice),
                       data=dat_exp3_abx, family = binomial(link = "logit"), 
                       control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_2afc_1)

# data from one participant was lost in Gorilla 6773e3ee866216d035ca4b45



