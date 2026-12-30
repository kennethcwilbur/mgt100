# MGT 100 Script 0: Getting started with R and RStudio ----
#
# Run this once before the first class. Plan on 20 minutes, most of it waiting for installs.
# Sections:
#   1. Install R and RStudio
#   2. Find your way around RStudio
#   3. R basics: objects, vectors, functions, help
#   4. Packages: install once, load every session
#   5. Choose a folder and test your setup with the class data
#   6. Where to get help
#
# Tags used in every class script:
#   PREDICT  guess the output before you run the next block
#   CHECK    what a correct result looks like
#   EXPLAIN  say in one sentence what the block did
#   TRY      change something and re-run. Quiz questions may come from these.


# 1. Install R and RStudio ----

# R is the language. RStudio is the app we write and run R in. Install R first, then RStudio.
#   R:        https://cloud.r-project.org/
#             Pick Windows or macOS. On a Mac, choose the build for your chip, Apple silicon (arm64)
#             or Intel (x86_64). Apple menu > About This Mac shows which one you have.
#   RStudio:  https://docs.posit.co/ide/user/download.html
#             Download the installer for your system. RStudio needs R, so install R first.
# Step-by-step guide, updated October 2026, with links for older Macs:
#   https://library.virginia.edu/data/research-software/r-and-r-studio
# If RStudio will not start or cannot find R:
#   https://docs.posit.co/ide/user/ide/guide/troubleshooting/desktop-will-not-start.html
# You do not need to update R or RStudio again this quarter.


# 2. Find your way around RStudio ----

# Open this file in RStudio with File > Open File. It appears top left, in the Script editor.
# Lines that start with # are comments. R skips them. Everything else is code.
# To run one line, put the cursor on it and press Ctrl+Enter (Windows) or Cmd+Return (Mac).
# The result appears bottom left, in the Console. Try it on the next line.

2 + 2

# CHECK: the Console shows [1] 4. The [1] numbers the first value on the line.
# To run several lines, highlight them and press Ctrl+Enter or Cmd+Return.
# Top right, the Environment pane lists the objects you create.
# Bottom right has tabs for Files, Plots, Packages and Help.
# It is a good habit to run each block and look at the result before you run the next one.


# 3. R basics ----

# The arrow <- stores a value under a name. The keyboard shortcut is Alt+minus.
x <- 5
x
# CHECK: the Console prints [1] 5, and x appears in the Environment pane.

# c() combines values into a vector. Most functions work on a whole vector at once.
heights <- c(64, 70, 68, 73)
heights * 2.54               # inches to centimeters, for every element
mean(heights)
# PREDICT: what will length(heights) return?
length(heights)

# A function is a name followed by parentheses. Its inputs, called arguments, go inside.
# Arguments can be named or given in order. These two lines do the same thing.
round(3.14159, digits = 2)
round(3.14159, 2)

# Text goes in quotes. Without quotes, R looks for an object with that name.
"heights"
heights
# EXPLAIN: in one sentence, what is the difference between the two lines above?

# To get help on a function, type a question mark before its name. The help page opens bottom right.
?mean
# Read Description, Usage and Arguments, then skip to the Examples at the bottom.

# R reports errors and warnings in red in the Console. Red text is not always bad.
#   Error:   the line did not run. Read the message, fix the line, run it again.
#   Warning: the line ran, but R wants you to know something.
# R is case sensitive, so capitalization matters. Remove the # from the next line and run it to see an error on purpose.
# Mean(heights)
# CHECK: Error in Mean(heights) : could not find function "Mean"


# 4. Packages ----

# R comes with thousands of functions, and packages add more. We use the tidyverse package every week.
# install.packages() installs a package once per computer. library() loads it in each new session.
# The next line installs the tidyverse only if it is missing. Read it as
#   "if the tidyverse is NOT already here, install it."
#   require() tries to load a package and returns TRUE or FALSE.
#   ! means "not", so !require("tidyverse") is TRUE when the package is missing.
#   if (condition) action   runs the action only when the condition is TRUE.
# A first install takes a few minutes and prints a lot of text. That is normal.
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)
# CHECK: a message lists the packages that loaded, such as ggplot2, dplyr and readr.
#        Lines under "Conflicts" are information, not errors.
# If an install stops to ask about compiling from source, answer no.
# If an install fails, restart R (Session > Restart R) and run the line again.

# The next lines install the packages we use in later weeks. Installing them now saves time later.
if (!require("mlogit")) install.packages("mlogit")
if (!require("ggrepel")) install.packages("ggrepel")
if (!require("gridExtra")) install.packages("gridExtra")


# 5. Choose a folder and test your setup with the class data ----

# The working directory is the folder where R saves files, and looks for files, unless you say otherwise.
getwd()                      # the folder R is using right now

# Choose a folder for this class and tell R to use it with setwd(). Edit the path to match your computer.
#   Windows:  setwd("C:/Users/yourname/Documents/mgt100")     use forward slashes, even on Windows
#   Mac:      setwd("/Users/yourname/Documents/mgt100")
# The folder must already exist. RStudio can write this line for you:
#   Session > Set Working Directory > Choose Directory.
# Until you choose a folder, the next line uses your home folder, which every computer has.
setwd("~")
getwd()
# CHECK: getwd() prints the folder you chose. Files you save below land there.

# The class data load straight from the course GitHub site. No download and no folders needed.
cust_dat <- read_csv("https://raw.githubusercontent.com/kennethcwilbur/mgt100/main/data/smartphone_customer_data.csv")
# CHECK: the Console reports the rows and columns, and cust_dat appears in the Environment pane.

glimpse(cust_dat)            # one line per column: name, type, first values

# A plot can be stored under a name, like any other object. Typing the name shows it.
# ggplot() names the data, aes() puts height on the horizontal axis, and geom_histogram() draws one bar per inch of height.
my_plot <- ggplot(cust_dat, aes(x = height)) + geom_histogram(binwidth = 1)
my_plot
# CHECK: a histogram appears in the Plots pane. Your setup works.

# ggsave() writes a plot to an image file in your working directory. You will submit files like this on Canvas.
ggsave("my_first_plot.png", my_plot, width = 6, height = 4)
# CHECK: my_first_plot.png appears in the Files pane. Click it to view the image.

# saveRDS() saves any R object to a file, and readRDS() loads it back, even in a later session.
saveRDS(my_plot, "my_first_plot.rds")
my_plot_again <- readRDS("my_first_plot.rds")
my_plot_again
# CHECK: the same histogram appears again.
# The data are simulated, to sidestep privacy and intellectual property concerns.

# Save this script with File > Save. Save scripts you write with the .R ending, in the folder you chose above.


# 6. Where to get help ----

# 1. The help page: ?function_name, or ??keyword to search all installed help pages.
# 2. Search the exact error text on the web. Stack Overflow usually has the answer.
# 3. An LLM such as Claude or ChatGPT. Paste the code and the error and ask it to explain.
#    Then verify the explanation by running the code.
# 4. Piazza, for class-specific questions. Please do not ask how to do the homework questions.
