# ============================================================
# Warehouse Cost Analysis (Public / Anonymized Version)
# ============================================================

# --- 1. Load Required Libraries ---
library(dplyr)
library(ggplot2)
library(lubridate)
library(stringr)
library(tidyr)
library(gridExtra)

# --- 2. Load and Prepare Data ---
# Replace with your own synthetic or public dataset
warehouse_data <- read.csv("your_data.csv", stringsAsFactors = FALSE)

warehouse_only <- warehouse_data %>%
  filter(Company == "Warehouse") %>%
  mutate(
    Amount_num  = as.numeric(gsub("[\\$,]", "", Amount)),
    Rate_num    = as.numeric(gsub("[\\$,]", "", Rate)),
    InvoiceDate = as.Date(InvoiceDateRaw, format = "%m/%d/%Y"),
    MonthNum    = as.numeric(format(InvoiceDate, "%m")),
    MonthLabel  = month.abb[MonthNum],
    Customer    = str_trim(Customer),
    RatingQty   = RatingQty,
    CaseQty     = CaseQty
  )

# ============================================================
# 3. Flow-Level Analysis
# ============================================================

# 3.1 Count of Charges
charge_counts <- warehouse_only %>%
  group_by(Flow) %>%
  summarise(NumCharges = n())

ggplot(charge_counts, aes(x = Flow, y = NumCharges, fill = Flow)) +
  geom_bar(stat = "identity") +
  labs(title = "Number of Charges by Flow", x = "Flow", y = "Number of Charges") +
  theme_minimal()

# 3.2 Cost Comparison
cost_summary <- warehouse_only %>%
  group_by(Flow) %>%
  summarise(TotalCost = sum(Amount_num), MeanCost = mean(Amount_num))

p1 <- ggplot(cost_summary, aes(x = Flow, y = TotalCost, fill = Flow)) +
  geom_bar(stat = "identity") +
  labs(title = "Total Cost by Flow", y = "Total Cost") +
  theme_minimal()

p2 <- ggplot(cost_summary, aes(x = Flow, y = MeanCost, fill = Flow)) +
  geom_bar(stat = "identity") +
  labs(title = "Mean Cost by Flow", y = "Mean Cost") +
  theme_minimal()

grid.arrange(p1, p2, ncol = 2)

# 3.3 Pie Chart: Total Cost Share
flow_costs <- warehouse_only %>%
  group_by(Flow) %>%
  summarise(TotalCost = sum(Amount_num)) %>%
  mutate(Percent = round(TotalCost / sum(TotalCost) * 100, 1))

ggplot(flow_costs, aes(x = "", y = TotalCost, fill = Flow)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = paste0(Percent, "%")), position = position_stack(vjust = 0.5)) +
  labs(title = "Total Warehouse Cost by Flow") +
  theme_void()

# ============================================================
# 4. Charge-Type Analysis
# ============================================================

# 4.1 Top 10 Charge Types
top10_charges <- warehouse_only %>%
  group_by(Charge.Type) %>%
  summarise(TotalCost = sum(Amount_num)) %>%
  arrange(desc(TotalCost)) %>%
  slice_head(n = 10)

ggplot(top10_charges, aes(x = reorder(Charge.Type, -TotalCost), y = TotalCost)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Top 10 Charge Types", x = "Charge Type", y = "Total Cost") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 4.2 Outbound: Top 5 Charge Types vs Other
charge_summary_out <- warehouse_only %>%
  filter(Flow == "Outbound") %>%
  group_by(Charge.Type) %>%
  summarise(TotalCost = sum(Amount_num)) %>%
  arrange(desc(TotalCost))

top5_out <- head(charge_summary_out, 5)
other_total_out <- sum(charge_summary_out$TotalCost[6:nrow(charge_summary_out)], na.rm = TRUE)

pie_data_out <- bind_rows(
  top5_out,
  data.frame(Charge.Type = "Other", TotalCost = other_total_out)
) %>%
  mutate(
    Percent = round(TotalCost / sum(TotalCost) * 100, 1),
    Label = ifelse(row_number() <= 2,
                   paste0(Charge.Type, "\n", Percent, "%"),
                   paste0(Percent, "%"))
  )

ggplot(pie_data_out, aes(x = "", y = TotalCost, fill = Charge.Type)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = Label), position = position_stack(vjust = 0.5), size = 4) +
  labs(title = "Outbound: Top 5 Charge Types vs Other") +
  theme_void()

# 4.3 Inbound: Top 5 Charge Types vs Other
charge_summary_in <- warehouse_only %>%
  filter(Flow == "Inbound") %>%
  group_by(Charge.Type) %>%
  summarise(TotalCost = sum(Amount_num)) %>%
  arrange(desc(TotalCost))

top5_in <- head(charge_summary_in, 5)
other_total_in <- sum(charge_summary_in$TotalCost[6:nrow(charge_summary_in)], na.rm = TRUE)

pie_data_in <- bind_rows(
  top5_in,
  data.frame(Charge.Type = "Other", TotalCost = other_total_in)
) %>%
  mutate(
    Percent = round(TotalCost / sum(TotalCost) * 100, 1),
    Label = ifelse(row_number() <= 2,
                   paste0(Charge.Type, "\n", Percent, "%"),
                   paste0(Percent, "%"))
  )

ggplot(pie_data_in, aes(x = "", y = TotalCost, fill = Charge.Type)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = Label), position = position_stack(vjust = 0.5), size = 4) +
  labs(title = "Inbound: Top 5 Charge Types vs Other") +
  theme_void()

# ============================================================
# 5. Customer-Level Analysis
# ============================================================

pie_data <- bind_rows(
  top4_customers,
  data.frame(Customer = "Other Customers", TotalCost = other_total)
) %>%
  mutate(
    Percent = round(TotalCost / sum(TotalCost) * 100, 1),
    Label = paste0(substr(Customer, 1, 10), "\n", Percent, "%")
  )

ggplot(pie_data, aes(x = "", y = TotalCost, fill = Customer)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = Label), position = position_stack(vjust = 0.5), size = 4) +
  labs(title = "Outbound: Top Customers vs Others") +
  theme_void()

# ============================================================
# 6. Regression Analysis
# ============================================================

run_regression <- function(data, flow, charge_type, predictors) {
  df <- data %>%
    filter(Flow == flow, Charge.Type == charge_type) %>%
    select(Amount_num, all_of(predictors)) %>%
    drop_na()

  model <- lm(as.formula(paste("Amount_num ~", paste(predictors, collapse = " + "))), data = df)

  print(summary(model))
  return(model)
}

# Example anonymized regression calls
reg_A <- run_regression(warehouse_only, "Outbound", "Charge Type A",
                        c("RatingQty", "Rate_num", "CaseQty"))

reg_B <- run_regression(warehouse_only, "Outbound", "Charge Type B",
                        c("RatingQty", "Rate_num", "CaseQty"))

reg_C <- run_regression(warehouse_only, "Inbound", "Charge Type C",
                        c("RatingQty", "Rate_num"))
