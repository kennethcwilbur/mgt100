# MGT 100 Week 1 class script: Visualization and Introduction ----
#
# Sections:
#   1. Data import (export comes in sections 2 and 6)
#   2. Data manipulation and summarization: the 5 verbs plus group_by
#   3. Univariate statistics
#   4. Univariate plots
#   5. Bivariate statistics
#   6. Bivariate plots
#
# New to R or RStudio? Run mgt100_00_script.R first.
# You can download mgt100_00_script.R at https://kennethcwilbur.github.io/mgt100/mgt100_00_script.R
# Run one block at a time: put the cursor on a line and press Ctrl+Enter (Windows) or Cmd+Return (Mac).
# Tags:
#   PREDICT  guess the output before you run the next block
#   CHECK    what a correct result looks like
#   EXPLAIN  say in one sentence what the block did
#   TRY      change something and re-run. Quiz questions may come from these.


# Setup ----
# Loads the tidyverse, installing it first if it is missing. Run this block at the start of every session.
# Read the first line as "if the tidyverse is NOT already here, install it":
#   require() tries to load a package and returns TRUE or FALSE.
#   ! means "not", so !require("tidyverse") is TRUE when the package is missing.
#   if (condition) action   runs the action only when the condition is TRUE.
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)


# 1. Data import ----

# read_csv() reads a csv file from a folder on your computer or from a web address.
# The arrow <- stores the result under the name cust_dat.
cust_dat <- read_csv("https://raw.githubusercontent.com/kennethcwilbur/mgt100/main/data/smartphone_customer_data.csv")
# CHECK: the Console reports the number of rows and columns. cust_dat appears in the Environment pane.

# Your first step with new data should always be to look at it.
glimpse(cust_dat)            # one line per column: name, type, first values
# View(cust_dat)             # remove the # to open the data as a spreadsheet in RStudio.
                             # Clicking cust_dat in the Environment pane does the same.

# Each row describes one customer and one purchase. The data are simulated, to sidestep privacy and IP concerns.
#   gender, height, handsize, age                 demographics; inches and years
#   gaming, chat, maps, video, social, reading    minutes per week in each type of app
#   total_minutes                                 the sum of the six usage variables
#   days_ago, years_ago                           time since purchase; years_ago is 1, 2 or 3
#   discount                                      the phone on a 10% discount at purchase, or NA if none
#   phone_id, brand, size_cat                     the phone bought (A1, A2, S1, S2, H1, H2), its brand,
#                                                 and s or l for a small or large screen
#   price, screen_size                            dollars and inches
#   review                                        the customer's short text review


# 2. Data manipulation and summarization: the 5 verbs plus group_by ----

# The pipe |> sends the result on its left into the function on its right.
#   cust_dat |> filter(age == 24)   is the same as   filter(cust_dat, age == 24)
# A chain of pipes reads top to bottom, one step per line.

## filter() keeps rows that meet a condition ----
# PREDICT: how will the result differ from cust_dat? Think rows and columns.
cust_dat |> filter(age == 24)
# CHECK: the same 20 columns, fewer rows, and every row shows age 24.
#        == tests whether two things are equal. A single = would not work here.

cust_dat |> filter(brand == "samsung", years_ago == 1)      # two conditions; both must hold

## arrange() sorts rows ----
cust_dat |> arrange(height)
cust_dat |> arrange(desc(height))                            # desc() reverses the order

## select() keeps columns ----
cust_dat |> select(height, handsize)
cust_dat |> select(-(gaming:reading))                        # the colon spans a range of columns; the minus drops it

## mutate() adds columns ----
cust_dat |> select(height) |> mutate(height_cm = 2.54 * height)
# CHECK: two columns. New columns appear at the right.

## summarize() collapses many rows into summary numbers ----
cust_dat |> summarize(avg_height = mean(height))

# group_by() first, and summarize() returns one row per group.
# PREDICT: how many rows will the next block return?
cust_dat |>
  group_by(brand) |>
  summarize(avg_height = mean(height), customers = n())
# CHECK: one row per brand. n() counts the rows in each group.

cust_dat |>
  group_by(brand, size_cat) |>
  summarize(customers = n()) |>
  arrange(desc(customers))
# The message about grouped output is information: the result is still grouped by brand.
# EXPLAIN: in one sentence, what does the block above compute?

# count() is a shortcut for group_by() followed by summarize(n = n()).
cust_dat |> count(brand)

# To keep a result, store it under a name instead of printing it.
n_by_age <- cust_dat |> count(age)
n_by_age

# TRY 1: Among customers who bought a large Samsung phone last year (years_ago == 1),
#        what is the average number of gaming minutes? Which verbs do you need, in which order?

## Export ----
# write_csv() writes a data frame to a csv file in R's working directory.
getwd()                                                      # the working directory. Files you write land here.
write_csv(n_by_age, "n_by_age.csv")
# CHECK: n_by_age.csv appears in the Files pane, bottom right.
#        To change the working directory, run setwd("path/to/your/folder") with your folder's full path,
#        or click Session > Set Working Directory > Choose Directory in RStudio.


# 3. Univariate statistics ----
# Univariate statistics describe one variable at a time. For a numeric variable we summarize its location and
# spread. For a categorical variable we count how often each value occurs.

## Numeric: height ----
cust_dat |>
  summarize(min = min(height), max = max(height),
            mean = mean(height), median = median(height), sd = sd(height))
# Do the minimum and maximum look reasonable for adult heights in inches? This is a quick first check of the data.

summary(cust_dat$height)     # base R's quick version. The $ pulls one column out of a data frame.

## Categorical: brand ----
cust_dat |> distinct(brand)                                  # the values that occur
cust_dat |> count(brand) |> mutate(share = n / sum(n))       # counts and shares
# CHECK: the shares add up to 1.

# TRY 2: discount is NA when no phone was on sale at purchase time. How many customers saw no
#        discount? Use is.na(discount) inside filter() or count(). Then, how many bought the
#        phone that was on discount? Compare discount with phone_id using ==.


# 4. Univariate plots ----

# Every ggplot has the same skeleton:
#   ggplot(data, aes(x = variable)) + geom_type()
# aes() maps variables to axes and colors. Layers are added with +, not with the pipe.

## Histogram: the distribution of a numeric variable ----
ggplot(cust_dat, aes(x = height)) + geom_histogram()
# The message says ggplot picked 30 bins. The bin width is an important setting: bins that are too wide can hide
# detail, and bins that are too narrow can obscure the overall shape.
ggplot(cust_dat, aes(x = height)) + geom_histogram(binwidth = 5)
ggplot(cust_dat, aes(x = height)) + geom_histogram(binwidth = 0.25)
# PREDICT: with 1-inch bins, will the distribution look like one bell curve, or like two humps?
ggplot(cust_dat, aes(x = height)) + geom_histogram(binwidth = 1)

## Boxplot: quartiles and outliers ----
ggplot(cust_dat, aes(y = height)) + geom_boxplot()
# The box spans the first to the third quartile. The line is the median. Whiskers reach 1.5 box
# lengths. Points beyond the whiskers are outliers.

## Bar chart: counts of a categorical variable ----
ggplot(cust_dat, aes(x = brand)) + geom_bar()

## Making a plot presentable ----
# The plots above are fine for exploring the data yourself. Before you show a plot to other people, add labels, a
# title and a source.
# The rules for an honest plot: start axes at zero, show all the data, label accurately, discretize
# and smooth judiciously, show uncertainty when relevant, cite sources, and make one point per chart.
ggplot(cust_dat, aes(x = brand)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Customers by brand",                         # once you see the chart, let the title state its point
       x = "Brand", y = "Customers",
       caption = "Source: MGT 100 simulated customer data") +
  theme_minimal()                                            # one of several themes; see ?theme_minimal


# 5. Bivariate statistics ----
# Bivariate statistics describe two variables at a time. The right summary depends on the types of the two variables.

## Numeric and numeric: correlation ----
# PREDICT: is the correlation between height and hand size positive or negative? Near 0 or near 1?
cust_dat |> summarize(r = cor(height, handsize))
# CHECK: r lies between -1 and 1.

## Numeric by categorical: one summary per group ----
cust_dat |>
  group_by(brand) |>
  summarize(mean_minutes = mean(total_minutes),
            median_minutes = median(total_minutes),
            sd_minutes = sd(total_minutes))

## Categorical and categorical: a two-way table ----
table(cust_dat$gender, cust_dat$brand)                       # table() is base R and prints a compact cross-tab that is easy to read
cust_dat |> count(gender, brand)                             # count() returns a tibble in long form, which is easy to plot and to pipe onward
# EXPLAIN: the two blocks above hold the same numbers. What differs, and when would you want each?


# 6. Bivariate plots ----
# Numeric and numeric: scatterplot. Numeric by categorical: boxplots or facets.
# Categorical and categorical: grouped bars.

## Scatterplot ----
# PREDICT: what shape will height against hand size make?
ggplot(cust_dat, aes(x = height, y = handsize)) + geom_point()

# alpha makes points translucent so dense areas show. geom_smooth() adds a fitted line with
# a band that shows its uncertainty. method = "lm" asks for a straight line; lm is R's linear model.
ggplot(cust_dat, aes(x = height, y = handsize)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm") +
  labs(title = "Hand size against height",
       x = "Height (inches)", y = "Hand size (inches)",
       caption = "Source: MGT 100 simulated customer data. Line: linear fit with 95% band.") +
  theme_minimal()

## Boxplots by group ----
ggplot(cust_dat, aes(x = brand, y = total_minutes)) + geom_boxplot()
# Compare with the group summaries in section 5. Which is easier to read?

## Facets: the same plot once per group ----
# The long way: one brand at a time. Note that data can be piped into ggplot().
cust_dat |>
  filter(brand == "apple") |>
  ggplot(aes(x = total_minutes)) + geom_histogram(binwidth = 25)

# The short way: facets draw one panel per group. vars() names the column that defines the panels.
# PREDICT: will the usage distributions differ across brands?
ggplot(cust_dat, aes(x = total_minutes)) +
  geom_histogram(binwidth = 25) +
  facet_grid(rows = vars(brand))
# CHECK: one panel per brand, stacked, sharing the x axis so the panels are comparable.
# EXPLAIN: why should the panels share the same axis scale?

## Grouped bars: two categorical variables ----
# fill = gender inside aes() colors the bars by gender, so each brand's bar splits in two.
ggplot(cust_dat, aes(x = brand, fill = gender)) + geom_bar()                     # stacked bars make totals easy to read but comparisons hard
ggplot(cust_dat, aes(x = brand, fill = gender)) + geom_bar(position = "dodge")   # side-by-side bars make comparisons easier

# Store the presentable version under a name, then show it.
brand_gender_plot <- ggplot(cust_dat, aes(x = brand, fill = gender)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("darkorange", "steelblue")) +                      # pick your own colors
  labs(title = "Customers by brand and gender",
       x = "Brand", y = "Customers", fill = "Gender",
       caption = "Source: MGT 100 simulated customer data") +
  theme_minimal()
brand_gender_plot

# TRY 3: Plot price against screen_size with one panel per brand: add facet_wrap(vars(brand)).
#        Which brand offers the larger screen near the 900 dollar price point?

## Export a plot ----
# ggsave() writes a stored plot to an image file in the working directory.
ggsave("brand_gender.png", brand_gender_plot, width = 6, height = 4)           # width and height in inches
# CHECK: brand_gender.png appears in the Files pane. Click it to view the image.


# Functions used in this script ----
#   setup and data:  library(), read_csv(), glimpse(), View(), getwd(), write_csv(), ggsave()
#   verbs:           filter(), arrange(), desc(), select(), mutate(), summarize(), group_by(), n(), count(), distinct()
#   statistics:      min(), max(), mean(), median(), sd(), summary(), cor(), table(), is.na()
#   plots:           ggplot(), aes(), geom_histogram(), geom_boxplot(), geom_bar(), geom_point(), geom_smooth(),
#                    facet_grid(), facet_wrap(), labs(), scale_fill_manual(), theme_minimal()
