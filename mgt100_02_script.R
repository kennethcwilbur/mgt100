# MGT 100 Week 2 class script: Segmentation and Market Mapping ----
#
# Sections:
#   1. Iris example: k-means on a classic data set
#   2. Standardizing variables
#   3. Running and graphing k-means on smartphone customers
#   4. Use PCA to map the smartphone market
#
# Run one block at a time: put the cursor on a line and press Ctrl+Enter (Windows) or Cmd+Return (Mac).
# Tags:
#   PREDICT  guess the output before you run the next block
#   CHECK    what a correct result looks like
#   EXPLAIN  say in one sentence what the block did
#   TRY      change something and re-run. Quiz questions may come from these.


# Setup ----
# Two packages today. Each line below installs a package only if it is missing, then library() loads it for this session.
# Read the first line as "if the tidyverse is NOT already here, install it":
#   require() tries to load a package and returns TRUE or FALSE.
#   ! means "not", so !require("tidyverse") is TRUE when the package is missing.
#   if (condition) action   runs the action only when the condition is TRUE.
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# ggrepel adds label layers to ggplot. ggplot2's own geom_text() prints each label exactly at its point, so labels of
# nearby points print on top of each other and become unreadable. ggrepel's geom_text_repel() pushes labels apart and
# away from the points, and draws a thin line from a label to its point when it had to move the label far.
# We use it in section 4 to name the phones on the market map.
if (!require("ggrepel")) install.packages("ggrepel")
library(ggrepel)


# 1. Iris example ----

# The iris data set ships with R. Edgar Anderson measured 150 iris flowers in the 1930s, 50 from each of three species,
# recording four lengths in centimeters: sepal length and width, petal length and width. The statistician R. A. Fisher
# used the data in a 1936 paper, and it has been the standard test case for classification methods ever since.
# Background: https://en.wikipedia.org/wiki/Iris_flower_data_set
# k-means is nearly as old. Stuart Lloyd wrote down the algorithm at Bell Labs in 1957, and James MacQueen named it
# "k-means" in 1967. Here we know the true species of every flower, so we can see how well the algorithm recovers them.
glimpse(iris)                                    # one line per column: name, type, first values

# Two of the four measurements are enough to tell the species apart by eye.
ggplot(iris, aes(x = Petal.Length, y = Petal.Width, color = Species)) +   # color = Species gives each species its own color
  geom_point() +
  labs(title = "Iris flowers by petal size and species", x = "Petal length (cm)", y = "Petal width (cm)",
       caption = "Source: Anderson (1935) and Fisher (1936), the iris data set in R") +
  theme_minimal()

# kmeans() needs the data and the number of segments, called centers. We ask for 3 because there are 3 species.
# It starts from randomly chosen centroids. Computers draw "random" numbers from a formula, and set.seed() fixes the
# formula's starting value, so everyone who runs this gets the same answer. nstart = 10 runs the algorithm from ten
# random starts and keeps the best result, because one start can stop at a poor solution, a local optimum.
# Both measurements are in centimeters, so the distances between flowers mix two variables with the same unit. Section 2
# shows what to do when the units differ.
set.seed(4321)
iris_fit <- iris |> select(Petal.Length, Petal.Width) |> kmeans(centers = 3, nstart = 10)

# kmeans() returns a list of named pieces. names() lists them, and $ pulls one out by name.
names(iris_fit)
iris_fit$size                                    # flowers per segment
iris_fit$centers                                 # the centroid of each segment: its average petal length and width
iris_fit$cluster                                 # the segment number of each flower, 1 to 3, in the order of the rows of iris

# Add the segment numbers to the data as a factor. factor() stores them as labels, not as quantities.
iris <- iris |> mutate(segment = factor(iris_fit$cluster))

# PREDICT: how will the colors in the next plot compare with the species plot above?
ggplot(iris, aes(x = Petal.Length, y = Petal.Width, color = segment)) +
  geom_point() +
  geom_point(data = as_tibble(iris_fit$centers), size = 5, color = "black") +   # a second layer with its own data: the centroids
  labs(title = "Three k-means segments and their centroids", x = "Petal length (cm)", y = "Petal width (cm)",
       color = "Segment", caption = "Source: the iris data set in R") +
  theme_minimal()
# CHECK: the same three groups as the species plot, but the colors may be shuffled: segment numbers are arbitrary labels.
# EXPLAIN: in one sentence, why does the algorithm need no species labels to draw this picture?

# We now have two labels for every flower: the species Anderson recorded, and the segment number the algorithm
# assigned from the petal measurements alone. We want to know how often the two labels agree. The standard tool for
# this is a confusion matrix, a table that counts the flowers for every pairing of an algorithm label with a true
# label. The name comes from what the table shows, which categories the algorithm confuses with one another.
# We build it with table(), which counts how many rows carry each value of a variable. First with one variable:
iris |> select(Species) |> table()
# CHECK: three species, 50 flowers each.
# Given two variables, table() counts the rows that carry each pair of values. This two-way table is the confusion matrix:
iris |> select(segment, Species) |> table()
# How to read it:
#   Each row is a segment the algorithm found. Read across a row to see which species its flowers really belong to.
#   Each column is a true species. Read down a column to see which segments the algorithm spread that species across.
#   Each cell counts the flowers with that pair of labels. Row totals match iris_fit$size. Column totals are 50.
# A perfect result puts all 50 flowers of a species in one cell and zeros in the rest of that row and that column.
# In textbooks the big cells sit on the diagonal, because predicted labels carry the same names as the true ones. Our
# segment numbers are arbitrary, so look for one big cell in each column instead. Every flower outside the big cell of
# its column is a flower the algorithm confused with another species.
# CHECK: one species sits alone in a segment of its own, with zeros in the rest of its row and its column. The other two
#        species share two segments, most of each species in one segment and a few flowers in the other. Add up the small
#        cells: 6 of 150 flowers sit with the wrong species, so petal size alone matched Anderson's species on 96 percent.
# We seldom know the truth like this. If we did, we might not need the algorithm. Sometimes we pay to label a small
# sample of customers and use it to check the segments. More often we judge segments by whether they are useful.
# TRY 1: change centers = 3 to centers = 2 in iris_fit, re-run the blocks above, and read the new confusion matrix.
#        Which two species does the algorithm merge, and why those two?


# 2. Standardizing variables ----

# Now we turn to the smartphone customers. The class data load straight from the course GitHub site.
cust_dat <- read_csv("https://raw.githubusercontent.com/kennethcwilbur/mgt100/main/data/smartphone_customer_data.csv")

# Segmentation groups customers who are similar on the attributes we choose. We start with two attributes, because two
# fit in a picture: weekly gaming minutes (a need for performance) and hand size (a need for a certain screen size).
sub <- cust_dat |> select(gaming, handsize)
sub

ggplot(sub, aes(x = gaming, y = handsize)) +
  geom_point(alpha = 0.3) +                      # alpha makes points see-through, so dense regions look darker
  labs(x = "Gaming minutes per week", y = "Hand size (inches)") +
  theme_minimal()
# Gaming minutes cannot go below zero, so the cloud has a hard left edge.

# Gaming is in minutes and hand size in inches. k-means measures distances between customers, and a distance of 100
# means something very different in minutes than in inches. Without a fix, the variable with the larger numbers would
# dominate the distances. Standardizing solves this. scale() subtracts each column's mean and divides by its standard
# deviation, so every column
# is measured in standard deviations from its own mean. scale() returns a matrix; as_tibble() turns it back into a table.
scl <- sub |> scale() |> as_tibble()
scl
# PREDICT: what will the mean and the standard deviation of each column be now?
scl |> summarize(across(everything(), mean))     # across() applies one function to several columns; everything() picks all of them
scl |> summarize(across(everything(), sd))
# CHECK: the means are 0, to rounding, and the standard deviations are 1.

# Redraw the plot with the standardized data.
ggplot(scl, aes(x = gaming, y = handsize)) +
  geom_point(alpha = 0.3) +
  labs(x = "Gaming (standard deviations from the mean)", y = "Hand size (standard deviations from the mean)") +
  theme_minimal()
# CHECK: the same cloud as before. Only the axis numbers changed, and 0 now marks the average customer on each axis.
# EXPLAIN: in one sentence, what does a hand size of 2 mean in the standardized data?


# 3. Running and graphing k-means on smartphone customers ----

## Four segments ----
# Same call as for iris, now on the standardized data. Suppose we believe there are four segments.
set.seed(4321)
fit4 <- kmeans(scl, centers = 4, nstart = 10)
fit4$size                                        # customers per segment
fit4$centers                                     # centroids in standardized units
sub <- sub |> mutate(segment = factor(fit4$cluster))

# A centroid is the average customer of a segment. In the original units it is the segment's mean on each attribute.
centroids <- sub |> group_by(segment) |> summarize(gaming = mean(gaming), handsize = mean(handsize), customers = n())
centroids
# CHECK: the same four points as fit4$centers, now in minutes and inches.

ggplot(sub, aes(x = gaming, y = handsize, color = segment)) +
  geom_point(alpha = 0.3) +
  geom_point(data = centroids, size = 5, color = "black") +
  labs(title = "Four k-means segments and their centroids",
       x = "Gaming minutes per week", y = "Hand size (inches)", color = "Segment",
       caption = "Source: MGT 100 simulated customer data") +
  theme_minimal()
# EXPLAIN: in one sentence, what decides which segment a customer belongs to?

## The algorithm, one step at a time ----
# The k-means algorithm: pick K centroids, assign each customer to the nearest one, move each centroid to the mean of
# its customers, and repeat until nothing changes. kmeans() takes a single assign-then-move step if we allow one iteration.
# We start from four hand-picked centroids in standardized units and collect every step in one table.
cents <- tibble(gaming = c(-1, 1, -1, 2), handsize = c(2, 1, -1, -1))   # tibble() builds a small table by hand
steps <- tibble()                                  # an empty table that will collect each step's assignments
cent_steps <- tibble()                             # an empty table that will collect each step's centroids
wss_by_step <- numeric(6)                          # six zeros, to be filled with each step's within-segment variation
for (step in 1:6) {                                # a for loop repeats the block; step takes the values 1, 2, ..., 6 in turn
  fit_step <- kmeans(scl, centers = cents, iter.max = 1, algorithm = "Lloyd")   # one step from the current centroids
  steps <- bind_rows(steps, scl |> mutate(step = step, segment = factor(fit_step$cluster)))   # bind_rows() stacks tables
  cent_steps <- bind_rows(cent_steps, cents |> mutate(step = step))              # the centroids that made this step's assignment
  wss_by_step[step] <- fit_step$tot.withinss       # [step] puts the value in position step of the vector
  cents <- as_tibble(fit_step$centers)             # the moved centroids feed the next step
}
# CHECK: R warns six times that kmeans "did not converge in 1 iteration". The warnings are expected, because we asked
#        for one iteration at a time.

# PREDICT: between step 1 and step 2, which way will each centroid move, and how will the borders change?
ggplot(steps, aes(x = gaming, y = handsize, color = segment)) +
  geom_point(alpha = 0.2, size = 0.7) +
  geom_point(data = cent_steps, size = 4, color = "black") +
  facet_wrap(vars(step), nrow = 2, labeller = label_both) +   # one panel per step; label_both prints "step: 1" instead of "1"
  labs(title = "k-means, six steps from hand-picked starting centroids",
       x = "Gaming (standardized)", y = "Hand size (standardized)", color = "Segment") +
  theme_minimal()

# The algorithm minimizes the total within-segment sum of squares: add up, over all customers, the squared distance
# from each customer to its centroid. kmeans() reports it as tot.withinss.
round(wss_by_step)
# CHECK: the total falls at every step and then flattens, so each step improves the fit by less than the step before.
fit4$tot.withinss
# CHECK: the full algorithm with ten random starts ends lower still.

## Choosing the number of segments ----
# From here on we segment on what customers do with their phones: the six usage variables.
usage_scl <- cust_dat |> select(gaming, chat, maps, video, social, reading) |> scale() |> as_tibble()

# The total within-segment sum of squares always falls as K rises. The elbow plot shows where the gains flatten out.
wss <- numeric(10)                                 # ten zeros, to be filled in
set.seed(1357)
for (k in 1:10) wss[k] <- kmeans(usage_scl, centers = k, nstart = 10)$tot.withinss
# PREDICT: where will the curve bend?
ggplot(tibble(k = 1:10, wss = wss), aes(x = k, y = wss)) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 1:10) +
  expand_limits(y = 0) +                           # the vertical axis starts at zero
  labs(title = "Elbow plot: within-segment variation by number of segments",
       x = "Number of segments (K)", y = "Total within-segment sum of squares") +
  theme_minimal()
# Reading the elbow is a judgment call, and it is not the only way to choose K. Two other ways are to run k-means on
# separate halves of the data and see at which K the centroids stay stable, or to compare the segments with an outside
# source of truth, as the species did for iris.
# Segments also have to be useful. Different teams use them for different purposes, so there is rarely one right K.

## Three usage segments ----
set.seed(1357)
seg_fit <- kmeans(usage_scl, centers = 3, nstart = 10)
cust_dat <- cust_dat |> mutate(segment = factor(seg_fit$cluster))
cust_dat |> count(segment)

# Profile the segments: average usage and demographics by segment. The mean of TRUE/FALSE values is a share.
segment_profile <- cust_dat |>
  group_by(segment) |>
  summarize(across(c(gaming, chat, maps, video, social, reading, age, height), mean),
            share_female = mean(gender == "female"),
            customers = n())
segment_profile

ggplot(segment_profile, aes(x = segment, y = gaming, fill = segment)) +   # fill colors the bars by segment
  geom_col(show.legend = FALSE) +                 # geom_col() draws one bar per row, with the height given by y
  labs(title = "Average gaming minutes by segment", x = "Segment", y = "Gaming minutes per week",
       caption = "Source: MGT 100 simulated customer data") +
  theme_minimal()
# TRY 2: give each segment a name that a manager would understand. Which usage columns separate the segments most?
#        Then change centers = 3 to centers = 5 in seg_fit, re-run the profile, and describe the most distinct new segment.
#        Change it back afterwards, because later classes use these three segments.

write_csv(segment_profile, "segment_profile.csv")
# CHECK: segment_profile.csv appears in the Files pane, in the folder getwd() prints.


# 4. Use PCA to map the smartphone market ----

# A market map places products on axes that matter to customers. We need one row per phone per year, with the phone's
# attributes and the averages of its buyers.
phone_map <- cust_dat |>
  group_by(years_ago, phone_id, brand) |>
  summarize(buyers = n(), price = mean(price), screen_size = mean(screen_size),
            handsize = mean(handsize), gaming = mean(gaming), age = mean(age)) |>
  ungroup()                                        # removes the grouping so later steps treat the table as one piece
# The message about grouped output is information: summarize() keeps the first grouping levels until ungroup() removes them.
phone_map
# CHECK: 18 rows, six phones in each of three years.

## One attribute: a map on a line ----
screen_map <- ggplot(phone_map, aes(x = screen_size, y = 0)) +   # y = 0 puts every phone on one horizontal line
  geom_point(aes(size = buyers)) +
  geom_text_repel(aes(label = phone_id)) +         # labels pushed apart so they stay readable
  facet_wrap(vars(years_ago), ncol = 1, labeller = label_both) +
  scale_y_continuous(breaks = NULL) +              # the vertical position carries no information, so no axis ticks
  labs(title = "Phones by screen size", x = "Screen size (inches)", y = NULL, size = "Buyers") +
  theme_minimal()
screen_map

## Two attributes: are larger phones bought by larger hands? ----
ggplot(phone_map, aes(x = screen_size, y = handsize)) +
  geom_point(aes(size = buyers)) +
  geom_text_repel(aes(label = phone_id)) +
  facet_wrap(vars(years_ago), labeller = label_both) +
  labs(title = "Phones by screen size and buyers' average hand size",
       x = "Screen size (inches)", y = "Average hand size of buyers (inches)", size = "Buyers",
       caption = "Source: MGT 100 simulated customer data") +
  theme_minimal()
# PREDICT: will the correlation between the two attributes be closer to 0 or to 1?
cor(phone_map$screen_size, phone_map$handsize)   # cor() measures how closely two variables move together, from -1 to 1
phone_map |> group_by(years_ago) |> summarize(r = cor(screen_size, handsize))   # the same correlation within each year
# The PCA below uses all 18 phones at once, so the pooled correlation is the one that matters for it.

## PCA compresses two attributes into one ----
# PCA finds new axes, called principal components, ordered by how much of the variation each carries. The first component
# is the single line that comes closest to all the points. Standardize first, as for k-means, so that units do not matter.
pca2 <- phone_map |> select(screen_size, handsize) |> scale() |> prcomp()
summary(pca2)                                      # "Proportion of Variance": the share of the variation each component carries
# CHECK: with two standardized attributes and a positive correlation, the first component carries (1 + correlation) / 2
#        of the variation. The more correlated two attributes are, the less we lose by replacing them with one axis.
pca2$rotation                                      # loadings: the recipe that mixes the original attributes into each component
# With two standardized attributes the two loadings are always equal in size, so the first component is the average of
# the two attributes, up to sign. With more attributes the loadings differ, and the recipe needs reading.

phone_map <- phone_map |> mutate(PC1_two = pca2$x[, 1])   # $x holds each phone's position on the new axes; [, 1] is column 1
ggplot(phone_map, aes(x = PC1_two, y = 0)) +
  geom_point(aes(size = buyers)) +
  geom_text_repel(aes(label = phone_id)) +
  facet_wrap(vars(years_ago), ncol = 1, labeller = label_both) +
  scale_y_continuous(breaks = NULL) +
  labs(title = "Phones on one axis that combines screen size and buyers' hand size",
       x = "First principal component", y = NULL, size = "Buyers") +
  theme_minimal()
screen_map                                       # the screen-size-only map again, for comparison
# CHECK: the phones appear in nearly the same order on both maps, possibly as mirror images. The sign of a component is
#        arbitrary, because PCA can report either end of an axis as the positive end.
# EXPLAIN: in one sentence, why do the two line maps look so alike?

## Five attributes: PCA finds the best two axes ----
pca5 <- phone_map |> select(price, screen_size, handsize, gaming, age) |> scale() |> prcomp()
summary(pca5)
# PREDICT: how much of the variation do the first two components carry together?
pca5$rotation

phone_map <- phone_map |> mutate(PC1 = pca5$x[, 1], PC2 = pca5$x[, 2])

market_map <- ggplot(phone_map, aes(x = PC1, y = PC2, color = brand)) +
  geom_point(aes(size = buyers), alpha = 0.7) +
  geom_text_repel(aes(label = phone_id), show.legend = FALSE) +   # show.legend = FALSE keeps the letter "a" out of the legend
  facet_wrap(vars(years_ago), labeller = label_both) +
  labs(title = "Smartphone market map: five attributes compressed to two",
       x = "First principal component", y = "Second principal component", size = "Buyers", color = "Brand",
       caption = "Source: MGT 100 simulated customer data.\nPCA on standardized price, screen size, buyers' hand size, gaming minutes and age.") +   # \n starts a new line
  theme_minimal()
market_map
# CHECK: three panels, six labeled points each, point size showing buyers. Compare with the one-attribute map above.
# TRY 3: keep only customers with years_ago == 2 and the six usage variables, scale them, and run prcomp().
#        What share of the variation do the first two components carry together?

ggsave("market_map.png", market_map, width = 9, height = 4)   # width and height in inches
# CHECK: market_map.png appears in the Files pane.


# Functions used in this script ----
#   data:         read_csv(), select(), mutate(), group_by(), summarize(), across(), everything(), count(), ungroup(),
#                 tibble(), as_tibble(), bind_rows(), factor(), table(), names(), glimpse(), cor(), write_csv()
#   standardize:  scale(), numeric(), for loops, [ ] indexing
#   k-means:      set.seed(), kmeans() with centers, nstart, iter.max and algorithm; $cluster, $centers, $size, $tot.withinss
#   PCA:          prcomp(), summary(); $rotation, $x
#   plots:        ggplot(), aes(), geom_point(), geom_col(), geom_line(), geom_text_repel(), facet_wrap(), label_both,
#                 expand_limits(), scale_x_continuous(), scale_y_continuous(), labs(), theme_minimal(), ggsave()
