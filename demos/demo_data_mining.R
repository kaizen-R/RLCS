library(RLCS)

##
## For data that already present the correct format, specifically, we require the user to inform of that.
## To do so, add the variable requires_encoding = FALSE to the training call.
## While many traditional LCS training datasets come in the right format,
## We expect it will be more common to require input data encoding, so the default is TRUE.
##

## Generate a demo dataset
demo_env1 <- rlcs_demo_secret1()
## Have a look:
sample_of_rows <- sample(1:nrow(demo_env1), 10, replace=F)
print(demo_env1[sample_of_rows,], row.names = F)

## Defaults will work but make things quite slow...
## Tuning some hyper-parameters makes it faster:
demo_params <- RLCS_hyperparameters(
  wildcard_prob = .6,
  rd_trigger = 20,
  mutation_probability = .2,
  parents_selection_mode = "tournament", ## Currently the only option, optional
  tournament_pressure = 0.5, ## New in v0.2.7: Tournament pressure is set to 0..1 range for proportion of correct set
  n_epochs = 40,
  deletion_trigger = 2,
  deletion_threshold = 0.95,
  max_pop_size = 50,
  max_encoding_bits = 0 ## The default: 0 means no encoding necessary.
  , keep_min_experience = TRUE
  , ucs_deletion = TRUE ## New in v0.2.4. But careful with Max Pop Size!
  , cs_subsumption = TRUE ## New in v0.2.7 Applies subsumption to Correct Set before calling GA...
  )

## Train an RLCS model with some specific hyperparameters
rlcs_model1 <- rlcs_train_sl(demo_env1, demo_params)

print(rlcs_model1)
plot(rlcs_model1)

## Better visualization of evolution process towards perfect ruleset
perfect_rules <- data.frame(rules = c("###0#", "###1#"),
                            classes=c("1", "0"))
# for(i in 1:100) {
#   rlcs_model1 <- rlcs_train_sl(demo_env1, demo_params
#                                , perfect_pop = perfect_rules)
#   # print(rlcs_model1)
#   # plot(rlcs_model1)
#   rlcs_visualize_tracker(rlcs_model1)
# }


## Which rule of the model would match the following "state"?
get_match_set("00101", rlcs_model1)
rlcs_predict_sl(data.frame(state="00101", class="1", predicted=-1), rlcs_model1)



## Slightly harder example: More bits strings mean larger search space:
demo_env1b <- rlcs_not_bit_4_10()
sample_of_rows <- sample(1:nrow(demo_env1b), 10, replace=F)
print(demo_env1b[sample_of_rows,], row.names = F)

## Defaults will work but make things quite slow...
## Tuning some hyper-parameters makes it faster:
demo_params <- RLCS_hyperparameters(
  wildcard_prob = .2,
  rd_trigger = 20,
  mutation_probability = .2,
  n_epochs = 6,
  deletion_trigger = 2,
  deletion_threshold = 0.95,
  max_pop_size = 600,
  keep_min_experience = TRUE
  )

t_start <- Sys.time()
rlcs_model1b <- rlcs_train_sl(demo_env1b, demo_params)
# rlcs_model1b <- rlcs_train_sl_ucs_s(demo_env1b, demo_params)
cat('execution time for data mining:', Sys.time()-t_start, '\n')
print(rlcs_model1b)
plot(rlcs_model1b)

# ## New v0.2.4 visual: Careful: Slows down the process!
# perfect_rules <- data.frame(rules = c('###0######', '###1######'),
#                             classes=c("1", "0"))
# rlcs_model1b <- rlcs_train_sl(demo_env1b, demo_params
#                               , perfect_pop = perfect_rules)
# print(rlcs_model1b); plot(rlcs_model1b)
# rlcs_visualize_tracker(rlcs_model1b)

## Let's try another, different example:
demo_env2 <- rlcs_demo_secret2()
## Have a look at the exercise:
print(demo_env2)
## Using defaults for Hyper parameters can work,
## it's just not necessarily a great idea, either for speed or accuracy...
rlcs_model2 <- rlcs_train_sl(demo_env2)

## Again you can look at the resulting model/population:
print(rlcs_model2)
plot(rlcs_model2)

## We could make it just as good on average, but a bit faster
demo_params <- RLCS_hyperparameters(
  wildcard_prob = .5,
  rd_trigger = 20,
  mutation_probability = .08,
  n_epochs = 120,
  deletion_trigger = 30,
  deletion_threshold = 0.6,
  max_pop_size = 1000)

rlcs_model2 <- rlcs_train_sl(demo_env2, demo_params)
print(rlcs_model2)
plot(rlcs_model2)

## Another SLOWER example, and as always, non-deterministic:
demo_params <- RLCS_hyperparameters(
  wildcard_prob = 0.5,
  n_epochs = 400,
  deletion_trigger = 50,
  deletion_threshold = 0.99
  , max_pop_size = 300
  , keep_min_experience = TRUE,
  , ucs_deletion = TRUE
  )

demo_env3 <- rlcs_mux6()

rlcs_model3 <- rlcs_train_sl(demo_env3, demo_params)
print(rlcs_model3)
plot(rlcs_model3)

## new in version 0.1.8, working on a function to simplify populations.
cleaner_rlcs_model3 <- rlcs_simplify_pop(rlcs_model3, demo_env3)
print(cleaner_rlcs_model3)
plot(cleaner_rlcs_model3)

## New v0.2.4 visual:
mux_6_perfect <- data.frame(rules = c("000###", "001###",
                                      "01#1##", "01#0##",
                                      "10##0#", "10##1#",
                                      "11###0", "11###1"),
                            classes = c(0,1,1,0,0,1,0,1))

rlcs_model3 <- rlcs_train_sl(demo_env3, demo_params,
                             perfect_pop = mux_6_perfect)
rlcs_visualize_tracker(rlcs_model3)







## Last example - Much SLOWER even, and as always, non-deterministic:
demo_params <- RLCS_hyperparameters(
  wildcard_prob = .5,
  rd_trigger = 25,
  mutation_probability = .04,
  n_epochs = 30,
  deletion_trigger = 5,
  deletion_threshold = 0.99,
  max_pop_size = 1000
  # , keep_min_experience = TRUE
  # , ucs_deletion = TRUE
  )

demo_env4 <- rlcs_mux11()
t_start <- Sys.time()
rlcs_model4 <- rlcs_train_sl(demo_env4, demo_params)
print(Sys.time()-t_start)
# print(rlcs_model4)
plot(rlcs_model4)

demo_env4$predicted <- rlcs_predict_sl(demo_env4, rlcs_model4)
with(demo_env4, table(class, predicted))

cleaner_rlcs_model4 <- rlcs_simplify_pop(rlcs_model4, demo_env4)
print(cleaner_rlcs_model4)
plot(cleaner_rlcs_model4)


## Impossible mining:
## This should return NULL instead of a model...
rlcs_train_sl(data.frame(state=c("11", "11"), class=c(1,0)),
              RLCS_hyperparameters(wildcard_prob=0.1,
                                   n_epochs = 50, deletion_trigger = 10,
                                   deletion_threshold=.999))
demo_env5 <- data.frame(state=c("11", "11"), class=c(1,0))
demo_params <- RLCS_hyperparameters(
  wildcard_prob = 0.5,
  n_epochs = 20,
  deletion_trigger = 5)
rlcs_model5 <- rlcs_train_sl(demo_env5, demo_params)
print(rlcs_model5)
## Plotting NULL is pointless... plot(rlcs_model5)
