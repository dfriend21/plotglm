library(tinytest)
library(DF2)

# for now I'm just testing that the function runs without errors - 
# I'm not testing the correctness of the output
test_mod <- function(...) {
  expect_silent(print(plot_glm(...)))
}

#-++++++++++++++++++++++++++++++++++++++++++++++
# 1-covariate models
#-++++++++++++++++++++++++++++++++++++++++++++++

test_mod(glm(mpg ~ disp, data = mtcars))
test_mod(glm(mtcars$mpg ~ mtcars$disp))
test_mod(glm(mtcars$mpg ~ mtcars$disp, data = mtcars))
test_mod(glm(mtcars$mpg ~ disp, data = mtcars))
test_mod(glm(mpg ~ mtcars$disp, data = mtcars))
test_mod(glm(mpg ~ disp + I(disp^2), data = mtcars))
test_mod(glm(mpg ~ I(disp^2), data = mtcars))
test_mod(glm(mpg ~ disp + I(disp^2) + I(disp^3), data = mtcars))
test_mod(glm(mtcars$mpg ~ mtcars$disp + I(mtcars$disp^2)))
test_mod(glm(mtcars$mpg ~ disp + I(disp^2), data = mtcars))

test_mod(glm(carb ~ disp, data = mtcars, family = poisson), type = "response")
test_mod(glm(carb ~ disp, data = mtcars, family = poisson), type = "link")
test_mod(glm(mtcars$carb ~ mtcars$disp, family = poisson), type = "response")
test_mod(glm(mtcars$carb ~ mtcars$disp, family = poisson), type = "link")
test_mod(glm(carb ~ disp, data = mtcars, family = poisson), type = "link", lims = c(0,1000))
test_mod(glm(carb ~ disp, data = mtcars, family = poisson), type = "response", lims = c(0,1000))

test_mod(glm(vs ~ disp, data = mtcars, family = binomial), type = "response")
test_mod(glm(vs ~ disp, data = mtcars, family = binomial), type = "response", lims = c(0,500))
test_mod(glm(vs ~ disp, data = mtcars, family = binomial), type = "link")

#-++++++++++++++++++++++++++++++++++++++++++++++
# 2-covariate models
#-++++++++++++++++++++++++++++++++++++++++++++++

test_mod(glm(mpg ~ disp + wt, data = mtcars))
test_mod(glm(mtcars$mpg ~ mtcars$disp + mtcars$wt))
test_mod(glm(mtcars$mpg ~ mtcars$disp + mtcars$wt, data = mtcars))
test_mod(glm(mtcars$mpg ~ disp + mtcars$wt, data = mtcars))
test_mod(glm(mpg ~ mtcars$disp + mtcars$wt, data = mtcars))
test_mod(glm(mpg ~ disp + I(disp^2) + wt + I(wt^2), data = mtcars))
test_mod(glm(mtcars$mpg ~ mtcars$disp + I(mtcars$disp^2) + mtcars$wt + I(mtcars$wt^2)))
test_mod(glm(mpg ~ I(disp^3) + wt, data = mtcars))
test_mod(glm(mtcars$mpg ~ mtcars$wt + I(mtcars$disp^2)))
test_mod(glm(mtcars$mpg ~ disp + I(disp^2) + wt, data = mtcars))

test_mod(glm(carb ~ disp + qsec, data = mtcars, family = poisson), type = "response")
test_mod(glm(carb ~ disp + qsec, data = mtcars, family = poisson), type = "link")
test_mod(glm(mtcars$carb ~ mtcars$disp + mtcars$qsec, family = poisson), type = "response")
test_mod(glm(mtcars$carb ~ mtcars$disp + mtcars$qsec, family = poisson), type = "link")
test_mod(glm(carb ~ disp + qsec , data = mtcars, family = poisson), type = "link", lims = list(disp = c(0,1000)))
test_mod(glm(carb ~ disp + wt , data = mtcars, family = poisson), type = "link", lims = list(disp = c(0,1000), wt = c(0, 10)))
test_mod(glm(carb ~ disp + wt, data = mtcars, family = poisson), type = "response", lims = list(disp = c(0,1000), wt = c(0, 10)))
test_mod(glm(carb ~ disp + wt + I(wt^2), data = mtcars, family = poisson), type = "response", lims = list(disp = c(0,1000), wt = c(0, 10)))

test_mod(glm(vs ~ disp + wt, data = mtcars, family = binomial), type = "response")
test_mod(glm(vs ~ disp + wt, data = mtcars, family = binomial), type = "link")
test_mod(glm(vs ~ disp + wt, data = mtcars, family = binomial), type = "response", lims = list(disp = c(0,500)))
test_mod(glm(vs ~ disp + wt + I(wt^2), data = mtcars, family = binomial), type = "link")
