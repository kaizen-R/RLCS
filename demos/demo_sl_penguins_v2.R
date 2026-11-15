## This new version is similar to the otherwise same demo from before
## With the IMPORTANT modification that it now avoids data leakage
## upon encoding numerical/categoricat data into the binary strings...

library(palmerpenguins)
library(RLCS)
library(ggplot2)
plot(penguins, col=as.factor(penguins$species))

penguins <- penguins[complete.cases(penguins),]
dim(penguins)

set.seed(1234) ## Only for "reproducibility", as the algorithm is stochastic
## Let's shuffle the data a bit:
penguins <- as.data.frame(penguins[sample(1:nrow(penguins), nrow(penguins), replace = F), ])
# head(train_environment, n=3)

## Train-test separation:
train_set <- sample(1:nrow(penguins),size = round(0.8*nrow(penguins)), replace = F)
train_environment <- penguins[train_set,]
test_environment <- penguins[-train_set,]
# head(test_environment, n=3)

# ## Test hiding relevant data points from training!
# dim(train_environment)
# train_environment <- train_environment[!train_environment$island == "Dream",]


max_bits <- 4

rosetta_penguins <- rlcs_rosetta_stone(train_environment,
                                    class_col=1,
                                    max_bits = max_bits)


train_environment <- cbind(train_environment, rosetta_penguins$model)


cat("Train Env. Size (nrows):", nrow(train_environment),'\n')
nchar(train_environment$state[1])

## Hyperparameters are key for performance of RLCS:
penguins_hyperparameters <- RLCS_hyperparameters(
  wildcard_prob = 0.3, ## Probability that covering will choose a wildcard char
  rd_trigger = 25, ## Smaller means more rules generated through GA tournament
  mutation_probability = 0.1,
  parents_selection_mode <- "tournament",
  tournament_pressure = 8,
  ## Most important parameters to vary so far:
  n_epochs = 400, ## Epochs to repeat process on train set
  deletion_trigger = 100, ## Number of epochs in between subsumption & deletion
  deletion_threshold = 0.99,
  max_pop_size = 600
)

## Remove duplicates derived from encoding!
rlcs_train_environment <- train_environment[, c("state", "class")]
rlcs_train_environment <- rlcs_train_environment |> dplyr::distinct()
cat("Train Env. Size (nrows), after regularization:", nrow(rlcs_train_environment),'\n')

## Doubling process with intermediate cleanup
t_start <- Sys.time()


## This here is the training. That's all there is to it!
penguins_classifier <- rlcs_train_sl(rlcs_train_environment,
                                 penguins_hyperparameters)

# ## SECRET TRICK: You can keep only the best rules of your model.
# ## (IF you're willing to accept the cost on Accuracy...)
# penguins_classifier <- RLCS:::.apply_deletion_sl(
#   penguins_classifier,
#   deletion_limit = 0.99,
#   max_pop_size = 400)

t_end <- Sys.time()
print(t_end - t_start) ## Training Runtime.


## Next we need to encode the test environment, using information from Train
## Thereby avoiding data leakage:
rosetta_test <- rlcs_rosetta_stone_recode(test_environment, 1, rosetta_penguins, max_bits = max_bits)
## Let's see how we could do testing:
test_environment <- cbind(test_environment, rosetta_test$model)
test_environment$predicted <- -1 ## Stands for not found
test_environment$predicted <- rlcs_predict_sl(test_environment, penguins_classifier, verbose=F)

head(test_environment)
table(test_environment[, c("class", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "class"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 2)))
length(penguins_classifier$condition_strings)
plot(penguins_classifier)


head(print(penguins_classifier), 100)
get_match_set(test_environment[1, "state"], penguins_classifier)

for(example in c(1, 3, 15)) {
  sample_result_set <- reverse_match_set(penguins_classifier, example, train_environment)
  train_environment$Match <- "No"
  train_environment$Match[sample_result_set] <- "Yes"

  g <- ggplot(train_environment) +
    geom_point(aes(x=bill_length_mm,
                   y=bill_depth_mm,
                   # y=Petal.Width,
                   colour = class,
                   shape=factor(Match),
                   alpha=.2,
                   # fill=NA,
                   size=.8)) +
    theme_bw()
  plot(g)
  train_environment$Match <- NULL
}

rlcs_rosetta_decode_rule(penguins_classifier, 1, rosetta_penguins)
train_environment[as.integer(reverse_match_set(penguins_classifier, 1, train_environment)), ]
rlcs_rosetta_decode_rule(penguins_classifier, 3, rosetta_penguins)
train_environment[as.integer(reverse_match_set(penguins_classifier, 3, train_environment)), ]
rlcs_rosetta_decode_rule(penguins_classifier, 15, rosetta_penguins)
train_environment[as.integer(reverse_match_set(penguins_classifier, 15, train_environment)), ]
