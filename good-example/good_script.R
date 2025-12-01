ins <- read.csv("insurance.csv")

ins$charge_log <- log(ins$charges)
ins$bmi_cat <- ifelse(ins$bmi > 30, "high", "normal")
ins$age2 <- ins$age^2

write.csv(ins, "insurance_intermediate.csv", row.names = FALSE)

sm <- ins[ins$smoker == "yes", ]
ns <- ins[ins$smoker == "no", ]

mean_charge_sm <- mean(sm$charges)
mean_charge_ns <- mean(ns$charges)

model1 <- lm(charges ~ age + bmi + children + smoker, data = ins)
model2 <- lm(charge_log ~ age + bmi + smoker + region, data = ins)

pred1 <- predict(model1)
pred2 <- predict(model2)

ins$pred1 <- pred1
ins$pred2 <- pred2

write.csv(ins, "insurance_final_output.csv", row.names = FALSE)

png("plot_age_charge.png")
plot(ins$age, ins$charges,
     xlab="age", ylab="charges",
     main="Age vs Charges")
lines(lowess(ins$age, ins$charges))
dev.off()

png("plot_bmi_charge.png")
plot(ins$bmi, ins$charges,
     xlab="BMI", ylab="charges",
     main="BMI vs Charges")
lines(lowess(ins$bmi, ins$charges))
dev.off()

png("plot_charges_regions.png")
regions <- unique(ins$region)
cols <- c("red", "blue", "green", "purple")
plot(1, type="n", xlim=c(min(ins$age), max(ins$age)),
     ylim=c(min(ins$charges), max(ins$charges)),
     xlab="Age", ylab="Charges",
     main="Charges by Region")
for(i in 1:length(regions)) {
  dat <- ins[ins$region == regions[i], ]
  points(dat$age, dat$charges, col=cols[i])
}
legend("topright", legend=regions, col=cols, pch=1)
dev.off()

png("plot_bmi_cat_box.png")
boxplot(charges ~ bmi_cat, data=ins, main="Charges by BMI Category")
dev.off()

png("plot_pred_vs_actual1.png")
plot(ins$charges, ins$pred1,
     xlab="Actual", ylab="Predicted",
     main="Predicted vs Actual (Model 1)")
abline(0, 1)
dev.off()

png("plot_pred_vs_actual2.png")
plot(ins$charge_log, ins$pred2,
     xlab="Actual Log", ylab="Predicted Log",
     main="Predicted vs Actual (Model 2)")
abline(0, 1)
dev.off()


#' Load and process the insurance data.
#'
#' @param path The path to the csv file containing the raw data
#'
#' @return A data frame containing the insurance data with three new columns:
#' charge_log, categorical_bmi and age_squared
load_and_process_data <- function(path) {
  insurance_data <- read.csv(path)

  insurance_data$charge_log <- log(insurance_data$charges)
  insurance_data$categorical_bmi <- ifelse(insurance_data$bmi > 30, "high", "normal")
  insurance_data$age_squared <- insurance_data$age^2

  insurance_data
}


#' Load and process the insurance data.
#'
#' @param path The path to the csv file containing the raw data
#'
#' @return A data frame containing the insurance data with three new columns:
#' charge_log, categorical_bmi and age_squared
fit_models <- function(data) {

}

make_figures <-

#' Load and process the insurance data.
#'
#' @param path The path to the csv file containing the raw data
#'
#' @return A data frame containing the insurance data with three new columns:
#' charge_log, categorical_bmi and age_squared
make_scatter_plots <- function(data) {

}

run_analysis <- function() {
  load_and_process_data()
  fit_models()
  make_figures()
}
