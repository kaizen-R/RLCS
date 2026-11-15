## This new version is similar to the otherwise same demo from before
## With the IMPORTANT modification that it now avoids data leakage
## upon encoding numerical/categoricat data into the binary strings...

library(RLCS) ## Assuming you've gotten the package installed by now...

## First let's review the base dataset Iris, just in case:
# head(iris, n=3)
plot(iris, col=as.factor(iris$Species))


set.seed(1234) ## Only for "reproducibility", as the algorithm is stochastic
## Let's shuffle the data a bit:
# iris <- iris[sample(1:nrow(iris), nrow(iris), replace = F), ]

## Train-test separation:
train_set <- sample(1:nrow(iris), size = round(0.8*nrow(iris)), replace = F)
train_environment <- iris[train_set,]
test_environment <- iris[-train_set,]
# head(test_environment, n=3)


max_bits <- 6
class_col <- 5

## The dataset needs encoding for RLCS input compatibility
## NOT part of the LCS Algorithm per-se, provided only for demo!
rosetta_iris <- rlcs_rosetta_stone(train_environment,
                                   class_col=class_col,
                                   max_bits = max_bits)
# head(rosetta_iris$model, n=3)

## For later:
train_environment <- cbind(train_environment, rosetta_iris$model)


nrow(train_environment)
nchar(train_environment$state[1])

## Hyperparameters are key for performance of RLCS:
iris_hyperparameters <- RLCS_hyperparameters(
  wildcard_prob = 0.6, ## Probability that covering will choose a wildcard char
  rd_trigger = 20, ## Smaller means more rules generated through GA tournament
  mutation_probability = 0.2,
  parents_selection_mode <- "tournament",
  tournament_pressure = 8,
  ## Most important parameters to vary so far:
  n_epochs = 800, ## Epochs to repeat process on train set
  deletion_trigger = 100, ## Number of epochs in between subsumption & deletion
  deletion_threshold = 0.95,
  max_pop_size = 600
)
# iris_hyperparameters <- RLCS_hyperparameters(
#   wildcard_prob = 0.4, ## Probability that covering will choose a wildcard char
#   rd_trigger = 20, ## Smaller means more rules generated through GA tournament
#   mutation_probability = 0.1,
#   parents_selection_mode <- "tournament",
#   tournament_pressure = 8,
#   ## Most important parameters to vary so far:
#   n_epochs = 400, ## Epochs to repeat process on train set
#   deletion_trigger = 50, ## Number of epochs in between subsumption & deletion
#   deletion_threshold = 0.85,
#   max_pop_size = 600
# )

## Doubling process with intermediate cleanup
t_start <- Sys.time()
# profvis::profvis(
#   rlcs_train_sl(train_environment,
#                 iris_hyperparameters)
# )
## This here is the training. That's all there is to it!
iris_classifier <- rlcs_train_sl(train_environment,
                              iris_hyperparameters)
t_end <- Sys.time()
print(t_end - t_start) ## Training Runtime.

## Let's see how we could do testing:
## Next we need to encode the test environment, using information from Train
## Thereby avoiding data leakage:
rosetta_test <- rlcs_rosetta_stone_recode(test_environment,
                                          class_col,
                                          rosetta_iris,
                                          max_bits = max_bits)
test_environment <- cbind(test_environment, rosetta_test$model)

## Let's see how we could do testing:
test_environment$predicted <- -1 ## Stands for not found
test_environment$predicted <- rlcs_predict_sl(test_environment, iris_classifier, verbose=F)

# head(test_environment)
table(test_environment[, c("class", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "class"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 3)))
length(iris_classifier$condition_strings)

## So what does it all look like?
head(print(iris_classifier), n=20)
mean(iris_classifier$cs)
sd(iris_classifier$cs)
plot(iris_classifier)

## NEW, Work in progress
cleaner_iris_classifier <- rlcs_simplify_pop(iris_classifier, train_environment)
print(cleaner_iris_classifier)
plot(cleaner_iris_classifier)
test_environment$predicted <- -1 ## Stands for not found
test_environment$predicted <- rlcs_predict_sl(test_environment, cleaner_iris_classifier, verbose=F)
table(test_environment[, c("class", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "class"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 2)))
length(cleaner_iris_classifier$condition_strings)





## Testing UCS deletion - v0.2.4
## Faster configuration...
iris_hyperparameters <- RLCS_hyperparameters(
  wildcard_prob = 0.6, ## Probability that covering will choose a wildcard char
  rd_trigger = 15, ## Smaller means more rules generated through GA tournament
  mutation_probability = 0.1,
  parents_selection_mode <- "tournament",
  tournament_pressure = 8,
  ## Most important parameters to vary so far:
  n_epochs = 150, ## Epochs to repeat process on train set
  deletion_trigger = 30, ## Number of epochs in between subsumption & deletion
  deletion_threshold = 0.95,
  max_pop_size = 3000
)
t_start <- Sys.time()

## This here is the training. That's all there is to it!
iris_classifier <- rlcs_train_sl(train_environment,
                                 iris_hyperparameters
                                 , keep_min_experience = TRUE
                                 , ucs_deletion = TRUE
                                 )
t_end <- Sys.time()
print(t_end - t_start) ## Training Runtime.

## Let's see how we could do testing:
test_environment$predicted <- -1 ## Stands for not found
test_environment$predicted <- rlcs_predict_sl(test_environment, iris_classifier, verbose=F)

# head(test_environment)
table(test_environment[, c("class", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "class"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 2)))
length(iris_classifier$condition_strings)

### Visualizing the Model some more ###


## Visualize how some of the generated rules correspond to the actual data:
## Here one proposed approach. Just for demo purposes.
library(ggplot2)

## Let's look at three example rules:
for(example in c(1, 2, 25)) {
  sample_result_set <- reverse_match_set(iris_classifier, example, train_environment)
  train_environment$Match <- "No"
  train_environment$Match[sample_result_set] <- "Yes"

  g <- ggplot(train_environment) +
    geom_point(aes(x=Petal.Length,
                   y=Petal.Width,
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

## Sorted by accuracy and generality, the LCS first few rules are informative:
head(print(iris_classifier), 20)

## Decoding rules from an RLCS population, using rosetta_stone object:
rlcs_rosetta_decode_rule(iris_classifier, 1, rosetta_iris)
rlcs_rosetta_decode_rule(iris_classifier, 2, rosetta_iris)
rlcs_rosetta_decode_rule(iris_classifier, 25, rosetta_iris)



