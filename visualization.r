library(ggplot2)
library(readr)
library(dplyr)

bank <- read_csv("BankChurners.csv")

print(dim(bank))
print(sum(is.na(bank)))
print(sum(duplicated(bank)))

# Data Cleaning
bank_clean <- bank %>%
  select(-starts_with("Naive_Bayes")) %>%                             # remove 2 model-output columns
  mutate(Gender = na_if(Gender, "Unknown")) %>% 
         #Marital_Status  = na_if(Marital_Status,  "Unknown"),
         #Income_Category = na_if(Income_Category,  "Unknown")) %>%   # "Unknown" = missing
  distinct() %>%                                                      # remove duplicate rows
  filter(!is.na(Gender),
         !is.na(Credit_Limit),
         Credit_Limit >= 0,
         Gender >= 0)                                                 # keep only valid values in our columns

# rows and columns after cleaning
print(dim(bank_clean))
write_csv(bank_clean, "BankChurners_clean.csv")

gender   <- bank_clean$Gender
credit_limit <- bank_clean$Credit_Limit

stats <- data.frame(
  Metric = c("Mean", "Median"),
  Value = c(mean(bank_clean$Credit_Limit, na.rm = TRUE),
            median(bank_clean$Credit_Limit, na.rm = TRUE))
)

# print(c(Min    = min(credit_limit),
#         Median = median(credit_limit),
#         Mean   = mean(credit_limit),
#         Max    = max(credit_limit)))
# 
# print(c(Min    = min(dependants),
#         Median = median(dependants),
#         Mean   = mean(dependants),
#         Max    = max(dependants)))

# number of customers
n <- nrow(bank_clean)

# each bar covers $1,000
bar_width <- 1000

# The bell curve, sized to match the bars
normal_curve <- function(x) {
  dnorm(x, mean(credit_limit), sd(credit_limit)) * n * bar_width
}


histogram <- ggplot(bank_clean, aes(x = Credit_Limit)) +
  
  geom_histogram(binwidth = bar_width, boundary = 0,
                 fill = "steelblue", colour = "white") +
  
  stat_function(fun = normal_curve, aes(colour = "Normal curve"),
                linewidth = 1) +
  
  expand_limits(x = 40000, y = 2500) +
  
  labs(title = "Histogram of distribution of the credit limit",
       x = "Credit Limit (US$)",
       y = "Frequency",
       colour = NULL) +
  
  geom_vline(data = stats,
             aes(xintercept = Value, color = Metric, linetype = Metric),
             linewidth = 1) +
  
  # Hide zero labels on both axes
  scale_x_continuous(
    labels = function(x) ifelse(x == 0, " ", x),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  scale_y_continuous(
    labels = function(y) ifelse(y == 0, " ", y),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add ONE zero at the bottom-left corner
  annotate("text",
           x = 0, y = 0,
           label = " 0",
           hjust = 1.4,
           vjust = 1.5,
           size = 3.5) +
  
  scale_color_manual(values = c("Mean" = "red", "Median" = "blue")) +
  
  scale_linetype_manual(values = c("Mean" = "solid", "Median" = "dashed")) +
  
  theme_minimal() +
  
  theme(
    axis.line = element_line(colour = "black"),
    axis.ticks = element_line(colour = "black"),
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(15, 25, 35, 35)
  ) +
  
  coord_cartesian(clip = "off")

print(histogram)

ggplot(bank_clean, aes(x = factor(gender), y = credit_limit)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", 
               shape = 3, size = 3.5, color = "red") +
  labs(title = "Comparison of Credit Limit between Males and Females",
       subtitle = "Horizontal line = Median | Red plus = Mean",
       x = "Gender",
       y = "Credit Limit (US$)") +
  theme_minimal()

# Wilcoxon rank-sum test: is Credit Limit different between males and females?
wilcox.test(Credit_Limit ~ Gender, data = bank_clean, conf.int = TRUE)
