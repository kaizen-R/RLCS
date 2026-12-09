# Versions History

## Upcoming work

Text encoding for binary input compatible with RLCS for NLP tasks is currently being
studied and is potentially interesting. More RL work is needed, as right now there
is no "actual" Policy being worked out, TD, SARSA, Q or otherwise. Actually XCS is not quite an XCS, rather still a ZCS.
Not included in the code itself in current version, although in the works (I maintain a separate WIP folder), 
are complicated demos and tests for hierarchical setups of multiple connected RLCS models, 
several performance testing setups (profvis, microbenchmark), tests for NLP 
applications (data encoding is not easy, as mentioned above), and an example RL setup 
with RLCS to optimise the RLCS hyperparameters themselves (!).

## v0.2.7

Lots of updates, and lots of bugs, I'm sure, to find. But all tests work, although decoding rules is a bit buggy right now.
We have a new option for data encoding, using classification trees. First results are promising.
We have Correct_Set subsumption now. Upon GA call, you can optionally require subsumption only to the Correct set, so as to maintain populations smaller (at the cost of more operations).
The call of GA is triggered differently, more regularly now, to be made comparable to other implementations.
The respect of young rules in Subsumption is now better & always enforced, while deletion can still delete you rules.
Metrics gathered about the RLCS execution can now be much more detailed, to be activated if one knows what a perfect ruleset looks like (while included in the code, no demo is showing how to do this as this is for development purposes for now).
I have now compared my executions to two other implementations, one in C, one in Python. RLCS is for some reason requiring more iterations, which is something I need to investigate further. But on the other hand, for comparable results with the
iris demo in the C example code, RLCS is faster and comparable or better classifier. For the Python example on Mux11, I get comparable results if I enforce 3x more iterations, but then I can run at the same overall runtime.
Which means! If I find why my version requires more iterations, and fix that, I can potentially have a faster implementation than the demos I found out there!
Not bad for a bit of R code...

## v0.2.6

Rosetta Stone encoding/re-coding of train/validation/test sets is now **hidden** from user view unless necessary.
For parallel training of multiple agents on varied train/validation, encoding is specific to each agent.
So they cannot be merged anymore, and so the demo for Iris using parallel agents requires to pre-encode
the input data. This is not best practice, as the encoding (using medians for each numerical column) itself then creates a scenario of some level of data leakage.
However this is not necessarily an issue for already binary encoded stated, e.g. for MNIST 49b demos.
All in all, code is now slightly cleaner.
The max_encoding_bits of the RLCS_Hyperparameters() class now will dictate whether the user expects data requires encoding and with up-to how many bits per variable.
If left to default, we accept (but validate) input data has a class and a state column, where the state column is in binary string format.
Finally, some calling parameters have been moved to "RLCS_Hyperparameters()" object, so as to simplify default calls to training, and facilitate grid search of hyperparameters.

## v0.2.5

For more serious evaluation, and not included in the library/demos, I did implement 
train/validation/test approaches for 5-fold stratified CV. However one important issue that also
warranted attention was the data leakage in which I used to incur with the rosetta stone.
A new rosetta stone function is introduced in this version to allow for re-use of train environment's
encoding for validation/test environments, ensuring that the generalization capabilities of the generated
RLCS model is not due to data leakage, which it was in some occasions before.
Also in testing is a C++ optimized version of my matching approach, however currently it's only faster
outside of a package, as per my performance (speed) tests. Curious...


## v0.2.4

Work in progress.
Adding UCS-style "deletion function", as optional call parameter for training.
The goal is to see and compare runtimes and convergence on different datasets, with and without deletion.
It's an "expensive" operation in terms of speed, though, for large populations.
And first test don't show much value upfront, compared to a version without it.
Fixed a couple of bugs:
- In rare occasions "perfect rules" get deleted. Adding minimum experience to include or not in subsumption helped.
- and sometimes others were duplicated (GA children, specifically), too.

## v0.2.3

My implementation was proving very poor at the "parity" problem. I had to add a "specify" option
in the style of UCS, however I didn't like to add a full separate step.
So instead I chose to add the specify option to the GA, reducing pressure for generalization in parents selection
and ensuring then the mutation step of algorithm pushes for specialization instead of random choice.

## v0.2.2

Not finished, really, but I want to do some pushes even if only as backup of progress.
Messy again, but fully functional. Much more validation of the implementation are being done,
although it doesn't necessarily show, as this is done in a new folder for parallel work.


## v0.2.1

Cleaned up code, fully functional (except for GPU support, currently not included).
Built on top of v0.2.0 with full matrix approach (lists discarded).
Reinforcement learning scenarios work again (not included in demos).
All demos and tests passed, removed most of commented code and debug calls.
One issue on my dev setup with some weird C++ call warnings but as this is currently not used, this is not worrying.

## v0.2.0

Moved from lists to matrices/vectors (semi-hidden version). Gained about 12% runtime over v0.1.9.
Switching to v0.2 because this changes underlying data model.
This is a first attempt at that, plenty of noise in the code, commented out tests...
But it works for some of the environments and is faster than before there!
Still a lot to re-work (predicting, printing), many more tests, clean up...
Work in progress...

## v0.1.9

Some code optimizations that make overall perf slightly better.
I did however break the GPU support somehow (will be fixed later, not considered urgent).

## v0.1.8

I came across a Paper that discussed algorithms to simplify XCS populations.
I here try my hand at it with the new function rlcs_simplify_pop().
I include an example of using it in the IRIS data mining example.

## v0.1.7

Version v0.1.7 is all about adding support for GPUs through the torch package.

Default usage is still through GPU, but if use_gpu is set to TRUE, you can try
to use torch with cuda or mps (Mac ARM) if available, which also falls back onto
CPU.

And clearly on M1, using torch is slower. Probably due to passing of data onto
torch-compatible tensor.


## v0.1.6

Version v0.1.6 implements new RCpp functions and most importantly also now uses
"environment()" for faster passing of arguments across functions.


## v0.1.5

Version v0.1.5 is a half-rework which in latest tests improves performance by 30 to 50%.
Normal calls do not implement the full set of improvements just yet.
Some of the most complicated demos do call the new version of the code, but it is mostly experimental.
It uses environments passing (instead of variables). Correct set identification is improved
by caching LCS vector of actions. sapply() calls have been mostly replaced by vapply().
And a few other changes.
Next version should be mostly about code clean-up.

## v0.1.4

Version v0.1.4 is supposed to be a bit more efficient than 0.1.3. Moreover, code
is prepared to support a concept of coverage per rule, which might help influence
subsumption in the future (but that new part is rather slow).
Parallel processing overhead still needs to be reviewed.
Not included in the examples per-se, but worked out separately, some RL is now
being used to test and choose RLCS Hyperparameters for some of the SL demos.

## v0.1.3

Version v0.1.3 now adds natively the option to do horizontal splits of the datasets to train sub-LCS agents. A cleaner use of matrices without
parent env overwrites and a corresponding change in RLCS class was added.
RL scenario being re-worked, stable but can be made faster.

## v0.1.2

Version v0.1.2 added support for (where available) foreach/doParallel, using validation sets to compare several agents trained in parallel, and more demos. It also
includes a much (much) faster matching step, which has a true positive impact on speed. The RLCS "rosetta stone" functionality also
makes it much easier to leverage RLCS on numerical data.

## v0.1.1

Essentially included more demos.

## v0.1.0

I guess it was the first "stable" version.
