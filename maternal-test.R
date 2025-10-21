rm(list=ls())
graphics.off()
cat("\f")


set.seed(123)

maternal_data <- data.frame(
  id = 1:100,
  age = round(rnorm(100, mean = 32, sd = 5), 1), 
  education_status = sample(
    c("junior_highschool", "senior_highschool", "higher"),
    100, replace = TRUE, prob = c(0.4, 0.5, 0.3)
  ),
  waterpipe_smoking_status = sample(
    c("never", "former", "current", "passive"),
    100, replace = TRUE, prob = c(0.7, 0.04, 0.1, 0.05)
  ),
  BMI = round(rnorm(100, mean = 25, sd = 5), 1),
  PTL = sample (c(0, 1), replace= TRUE, prob=c(0.9,0.6))
)

maternal_data$education_status <- factor(
  maternal_data$education_status,
  levels = c("junior_highschool", "senior_highschool", "higher")
)

maternal_data$waterpipe_smoking_status <- factor(
  maternal_data$waterpipe_smoking_status,
  levels = c("never", "former", "current", "passive")
)


PTL_group <- maternal_data[maternal_data$PTL == 1, ]

NO_PTL_group <- maternal_data[maternal_data$PTL==0 , ]


var.test(PTL_group$age, NO_PTL_group$age)


#p-value = 0.1391
t.test(NO_PTL_group$age, PTL_group$age, var.equal = FALSE )

maternal_data$PTL <- factor(maternal_data$PTL, levels=c("0", "1"))
?chisq.test()
a <-chisq.test(NO_PTL_group$education_status, PTL_group$education_status, simulate.p.value = TRUE, B=1000)
b <- fisher.test(NO_PTL_group$education_status, PTL_group$education_status)

c <-lm(maternal_data$BMI~maternal_data$PTL, data = maternal_data)
summary(c)
