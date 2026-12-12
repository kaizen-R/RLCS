## This new version is similar to the otherwise same demo from before
## With the IMPORTANT modification that it now avoids data leakage
## upon encoding numerical/categoricat data into the binary strings...

library(RLCS) ## Assuming you've gotten the package installed by now...

## First let's review the base dataset Iris, just in case:
# head(iris, n=3)
plot(iris, col=as.factor(iris$Species))


set.seed(123) ## Only for "reproducibility", as the algorithm is stochastic
## Let's shuffle the data a bit:
# iris <- iris[sample(1:nrow(iris), nrow(iris), replace = F), ]

## Train-test separation:
train_set <- sample(1:nrow(iris), size = round(0.8*nrow(iris)), replace = F)
train_environment <- iris[train_set,]
test_environment <- iris[-train_set,]

class_col <- 5

## Hyperparameters are key for performance of RLCS:
iris_hyperparameters <- RLCS_hyperparameters(
  wildcard_prob = 0.6, ## Probability that covering will choose a wildcard char
  rd_trigger = 20, ## Smaller means more rules generated through GA tournament
  mutation_probability = 0.2,
  ## Most important parameters to vary so far:
  n_epochs = 800, ## Epochs to repeat process on train set
  deletion_trigger = 100, ## Number of epochs in between subsumption & deletion
  deletion_threshold = 0.95,
  max_pop_size = 600,
  max_encoding_bits = 6 ## Values in {1..6}, to encode as an upper limit, per variable
  , encoding_method = "medians"
)

## Doubling process with intermediate cleanup
t_start <- Sys.time()

## This here is the training. That's all there is to it!
iris_classifier <- rlcs_train_sl(train_environment,
                                 iris_hyperparameters,
                                 class_col = class_col)
t_end <- Sys.time()
print(t_end - t_start) ## Training Runtime.

## Let's see how we could do testing:
test_environment$predicted <- rlcs_predict_sl(test_environment, iris_classifier, verbose=F)

# head(test_environment)
table(test_environment[, c("Species", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "Species"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 3)))
length(iris_classifier$condition_strings)
head(print(iris_classifier))



# ## New in v0.2.7: Different encoding method, something slightly cleverer...
## Hyperparameters are key for performance of RLCS:
iris_hyperparameters <- RLCS_hyperparameters(
  wildcard_prob = 0.6, ## Probability that covering will choose a wildcard char
  rd_trigger = 20, ## Smaller means more rules generated through GA tournament
  mutation_probability = 0.2,
  tournament_pressure = 0.5,
  ## Most important parameters to vary so far:
  n_epochs = 400, ## Epochs to repeat process on train set
  deletion_trigger = 20, ## Number of epochs in between subsumption & deletion
  deletion_threshold = 0.95,
  max_pop_size = 600,
  max_encoding_bits = 4 ## Values in {1..6}, to encode as an upper limit, per variable
  , keep_min_experience = TRUE
  , ucs_deletion = TRUE
  , cs_subsumption = TRUE
  , encoding_method = "decision_trees"
)

## Doubling process with intermediate cleanup
t_start <- Sys.time()

## This here is the training. That's all there is to it!
iris_classifier <- rlcs_train_sl(train_environment,
                                 iris_hyperparameters,
                                 class_col = class_col)
t_end <- Sys.time()
print(t_end - t_start) ## Training Runtime.

## Let's see how we could do testing:
test_environment$predicted <- rlcs_predict_sl(test_environment, iris_classifier, verbose=F)

# head(test_environment)
table(test_environment[, c("Species", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "Species"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 3)))
length(iris_classifier$condition_strings)
head(print(iris_classifier))


## So what does it all look like?
head(print(iris_classifier), n=20)
mean(iris_classifier$cs)
sd(iris_classifier$cs)
plot(iris_classifier)

### Visualizing the Model ###

## Visualize how some of the generated rules correspond to the actual data:
## Here one proposed approach. Just for demo purposes.
library(ggplot2)

## To better read the rules and understand them, we need to add the encoded data:
rosetta_train_environment <- rlcs_rosetta_stone(train_environment,
                                                class_col=class_col,
                                                max_bits = iris_hyperparameters$max_encoding_bits
                                                , method = "decision_trees")
rosetta_train_environment$model[,c("state", "class")] |> dplyr::distinct()
encoded_train_environment <- cbind(train_environment, rosetta_train_environment$model[, c("state", "class")])
## Let's look at three example rules:
for(example in c(1, 3, 7)) {
  sample_result_set <- reverse_match_set(iris_classifier,
                                         example,
                                         encoded_train_environment)
  encoded_train_environment$Match <- "No"
  encoded_train_environment$Match[sample_result_set] <- "Yes"

  g <- ggplot(encoded_train_environment) +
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
  encoded_train_environment$Match <- NULL
}

## Sorted by accuracy and generality, the LCS first few rules are informative:
head(print(iris_classifier), 10)

## Decoding rules from an RLCS population, using rosetta_stone object:
rlcs_rosetta_decode_rule(iris_classifier, 1, rosetta_train_environment) ## To be reviewed...
rlcs_rosetta_decode_rule(iris_classifier, 3, rosetta_train_environment)
rlcs_rosetta_decode_rule(iris_classifier, 7, rosetta_train_environment)

## Caring about explaining the model:
## This is slow, but can make a model MUCH more interpretable:
cleaner_iris_classifier <- rlcs_simplify_pop(iris_classifier, encoded_train_environment)
print(cleaner_iris_classifier)
plot(cleaner_iris_classifier)

test_environment$predicted <- NULL ## Let's clean up the test environment
## Or equivalent:
# test_environment <- iris[-train_set,] ## Predict will encode based on training data...
test_environment$predicted <- rlcs_predict_sl(test_environment, cleaner_iris_classifier, verbose=F)

table(test_environment[, c("Species", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "Species"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 2)))
length(cleaner_iris_classifier$condition_strings)

