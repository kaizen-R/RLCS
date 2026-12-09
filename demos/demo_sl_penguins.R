library(palmerpenguins)
library(RLCS)
library(ggplot2)
plot(penguins, col=as.factor(penguins$species))
penguins <- penguins[complete.cases(penguins),]
class_col <- 1
# rlcs_penguins <- rlcs_rosetta_stone(penguins[complete.cases(penguins),],
#                                     class_col=1,
#                                     max_bits = 4)
#
#
# full_dataset <- cbind(as.data.frame(penguins[complete.cases(penguins),]), rlcs_penguins$model)

set.seed(1234) ## Only for "reproducibility", as the algorithm is stochastic
## Let's shuffle the data a bit:
# full_dataset <- full_dataset[sample(1:nrow(full_dataset), nrow(full_dataset), replace = F), ]
# head(full_dataset, n=3)

## Train-test separation:
train_set <- sample(1:nrow(penguins),size = round(0.8*nrow(penguins)), replace = F)
train_environment <- penguins[train_set,]
test_environment <- penguins[-train_set,]
# head(test_environment, n=3)
cat("Train Env. Size (nrows):", nrow(train_environment),'\n')


## Hyperparameters are key for performance of RLCS:
penguins_hyperparameters <- RLCS_hyperparameters(
  wildcard_prob = 0.3, ## Probability that covering will choose a wildcard char
  rd_trigger = 25, ## Smaller means more rules generated through GA tournament
  mutation_probability = 0.1,
  parents_selection_mode <- "tournament",
  tournament_pressure = .5,
  ## Most important parameters to vary so far:
  n_epochs = 400, ## Epochs to repeat process on train set
  deletion_trigger = 100, ## Number of epochs in between subsumption & deletion
  deletion_threshold = 0.99,
  max_pop_size = 600,
  max_encoding_bits = 4 ## Introduce regularization, too
)


# rlcs_train_environment <- train_environment[, c("state", "class")]
# rlcs_train_environment <- rlcs_train_environment |> dplyr::distinct()
# cat("Train Env. Size (nrows), after regularization:", nrow(rlcs_train_environment),'\n')

## Doubling process with intermediate cleanup
t_start <- Sys.time()


## This here is the training. That's all there is to it!
penguins_classifier <- rlcs_train_sl(train_environment,
                                 penguins_hyperparameters,
                                 class_col = class_col)

# ## SECRET TRICK: You can keep only the best rules of your model.
# ## (IF you're willing to accept the cost on Accuracy...)
# penguins_classifier <- RLCS:::.apply_deletion_sl(
#   penguins_classifier,
#   deletion_limit = 0.99,
#   max_pop_size = 400)

t_end <- Sys.time()
print(t_end - t_start) ## Training Runtime.

## Let's see how we could do testing:
test_environment$predicted <- rlcs_predict_sl(test_environment, penguins_classifier, verbose=F)

head(test_environment)
table(test_environment[, c("species", "predicted")])
print(paste("Accuracy:", round(sum(sapply(1:nrow(test_environment), \(i) {
  ifelse(test_environment[i, "species"] == test_environment[i, "predicted"], 1, 0)
}))/nrow(test_environment), 2)))
length(penguins_classifier$condition_strings)
plot(penguins_classifier)


head(print(penguins_classifier), 100)

## To better read the rules and understand them, we need to add the encoded data:
rosetta_train_environment <- rlcs_rosetta_stone(train_environment,
                                                class_col=class_col,
                                                max_bits = penguins_hyperparameters$max_encoding_bits)
encoded_train_environment <- cbind(train_environment,
                                   rosetta_train_environment$model[, c("state", "class")])
for(example in c(1, 2, 18)) {
  sample_result_set <- reverse_match_set(penguins_classifier,
                                         example,
                                         encoded_train_environment)
  encoded_train_environment$Match <- "No"
  encoded_train_environment$Match[sample_result_set] <- "Yes"

  g <- ggplot(encoded_train_environment) +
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
  encoded_train_environment$Match <- NULL
}

rlcs_rosetta_decode_rule(penguins_classifier, 1, rosetta_train_environment)
encoded_train_environment[as.integer(reverse_match_set(penguins_classifier, 1, encoded_train_environment)), ]
rlcs_rosetta_decode_rule(penguins_classifier, 2, rosetta_train_environment)
encoded_train_environment[as.integer(reverse_match_set(penguins_classifier, 2, encoded_train_environment)), ]
rlcs_rosetta_decode_rule(penguins_classifier, 18, rosetta_train_environment)
encoded_train_environment[as.integer(reverse_match_set(penguins_classifier, 18, encoded_train_environment)), ]
