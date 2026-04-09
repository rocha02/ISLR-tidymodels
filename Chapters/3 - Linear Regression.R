
library(MASS) # For Boston data set
library(tidymodels)
library(ISLR)

# 3.1 Simple linear regression ----------------------------------------------------------------

# Link: https://emilhvitfeldt.github.io/ISLR-tidymodels-labs/03-linear-regression.html

# The Boston data set contains various statistics for 506 neighborhoods in Boston. We will build a
# simple linear regression model that related the median value of owner-occupied homes (medv) as
# the response with a variable indicating the percentage of the population that belongs to a lower
# status (lstat) as the predictor.

# Create a parsnip specification for a linear regression model.

lm_spec <- linear_reg() |>
  set_mode("regression") |>
  set_engine("lm")

lm_spec

# Fit the model to the Boston data set.

lm_fit <- lm_spec %>%
  fit(medv ~ lstat, data = Boston)

lm_fit

# The result of this fit is a parsnip model object. This object contains the underlying fit as
# well as some parsnip-specific information. If we want to look at the underlying fit object we
# can access it with lm_fit$fit or with

lm_fit %>%
  pluck("fit")

# The lm object has a nice summary() method that shows more information about the fit,
# including parameter estimates and lack-of-fit statistics.

lm_fit %>%
  pluck("fit") %>%
  summary()

# We can use packages from the broom package to extract key information out of the model objects
# in tidy formats. The tidy() function returns the parameter estimates of a lm object

tidy(lm_fit)

# and glance() can be used to extract the model statistics.

glance(lm_fit)

# Suppose that we like the model fit and we want to generate predictions, we would typically use
# the predict() function like so:

predict(lm_fit)
# But this produces an error when used on a parsnip model object. This is happening because we
# need to explicitly supply the data set that the predictions should be performed on via the
# new_data argument

predict(lm_fit, new_data = Boston)

# Notice how the predictions are returned as a tibble. This will always be the case for parsnip
# models, no matter what engine is used. This is very useful since consistency allows us to
# combine data sets easily.

# We can also return other types of predicts by specifying the type argument.
# Setting type = "conf_int" return a 95% confidence interval.

predict(lm_fit, new_data = Boston, type = "conf_int")

# If you want to evaluate the performance of a model, you might want to compare the observed
# value and the predicted value for a data set.

bind_cols(
  predict(lm_fit, new_data = Boston), Boston) |>
  dplyr ::select(medv, .pred)

# You can get the same results using the augment() function to save you a little bit of typing.

augment(lm_fit, new_data = Boston) %>%
  dplyr ::select(medv, .pred)

# 3.2 Multiple linear regression --------------------------------------------------------------

# The multiple linear regression model can be fit in much the same way as the simple linear
# regression model. The only difference is how we specify the predictors. We are using the same
# formula expression y ~ x, but we can specify multiple values by separating them with +s.

lm_fit2 <- lm_spec %>%
  fit(medv ~ lstat + age, data = Boston)

lm_fit2

# Everything else works the same. From extracting parameter estimates

tidy(lm_fit2)

# to predicting new values

predict(lm_fit2, new_data = Boston)

# A shortcut when using formulas is to use the form y ~ . which means; set y as the response
# and set the remaining variables as predictors. This is very useful if you have a lot of
# variables and you don’t want to type them out.

lm_fit3 <- lm_spec %>%
  fit(medv ~ ., data = Boston)

lm_fit3

tidy(lm_fit3)

glance(lm_fit3)

# 3.3 Interaction terms ------------------------------------------------------------------------

# Adding interaction terms is quite easy to do using formula expressions. However, the syntax
# used to describe them isn’t accepted by all engines so we will go over how to include
# interaction terms using recipes as well.

# There are two ways on including an interaction term; x:y and x * y

  # x:y will include the interaction between x and y,
  # x * y will include the interaction between x and y, x, and y, i.e. it is short for x:y + x + y.

# with that out of the way let expand lm_fit2 by adding an interaction term

lm_fit4 <- lm_spec %>%
  fit(medv ~ lstat * age, data = Boston)

lm_fit4

# note that the interaction term is named lstat:age.

# Sometimes we want to perform transformations, and we want those transformations to be applied,
# as part of the model fit as a pre-processing step. We will use the recipes package for this task.

# We use the step_interact() to specify the interaction term. Next, we create a workflow object to
# combine the linear regression model specification lm_spec with the pre-processing specification
# rec_spec_interact which can then be fitted much like a parsnip model specification.

rec_spec_interact <- recipe(medv ~ lstat + age, data = Boston) %>%
  step_interact(~ lstat:age)

lm_wf_interact <- workflow() %>%
  add_model(lm_spec) %>%
  add_recipe(rec_spec_interact)

lm_wf_interact %>% fit(Boston)

# Notice that since we specified the variables in the recipe we don’t need to specify them when
# fitting the workflow object. Furthermore, take note of the name of the interaction term.
# step_interact() tries to avoid special characters in variables.


# 3.5 Non-linear transformations of the predictors --------------------------------------------

# Much like we could use recipes to create interaction terms between values are we able to apply
# transformations to individual variables as well. If you are familiar with the dplyr package
# then you know how to mutate() which works in much the same way using step_mutate().

# You would want to keep as much of the pre-processing inside recipes such that the transformation
# will be applied consistently to new data.

rec_spec_pow2 <- recipe(medv ~ lstat, data = Boston) %>%
  step_mutate(lstat2 = lstat ^ 2)

lm_wf_pow2 <- workflow() %>%
  add_model(lm_spec) %>%
  add_recipe(rec_spec_pow2)

lm_wf_pow2 %>% fit(Boston)

# You don’t have to hand-craft every type of linear transformation since recipes have a bunch
# created already here such as step_log() to take logarithms of variables.

rec_spec_log <- recipe(medv ~ lstat, data = Boston) %>%
  step_log(lstat)

lm_wf_log <- workflow() %>%
  add_model(lm_spec) %>%
  add_recipe(rec_spec_log)

lm_wf_log %>% fit(Boston)

# 3.6 Qualitative predictors ------------------------------------------------------------------

# We will now turn our attention to the Carseats data set. We will attempt to predict Sales of
# child car seats in 400 locations based on a number of predictors. One of these variables is
# ShelveLoc which is a qualitative predictor that indicates the quality of the shelving location.
# ShelveLoc takes on three possible values

    # Bad
    # Medium
    # Good

# If you pass such a variable to lm() it will read it and generate dummy variables automatically
# using the following convention.

Carseats %>%
  pull(ShelveLoc) %>%
  contrasts()

# So we have no problems including qualitative predictors when using lm as the engine.

lm_spec %>%
  fit(Sales ~ . + Income:Advertising + Price:Age, data = Carseats)

# However, as with so many things, we can not always guarantee that the underlying engine knows
# how to deal with qualitative variables. Recipes can be used to handle this as well.
# The step_dummy() will perform the same transformation of turning 1 qualitative with C levels
# into C-1 indicator variables. While this might seem unnecessary right now, some of the engines,
# later on, do not handle qualitative variables and this step would be necessary.

# We are also using the all_nominal_predictors() selector to select all character and factor
# predictor variables. This allows us to select by type rather than having to type out the names.

rec_spec <- recipe(Sales ~ ., data = Carseats) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_interact(~ Income:Advertising + Price:Age)

lm_wf <- workflow() %>%
  add_model(lm_spec) %>%
  add_recipe(rec_spec)

lm_wf %>% fit(Carseats)
