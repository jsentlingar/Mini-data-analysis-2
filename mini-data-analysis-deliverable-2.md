# Mini Data-Analysis: Deliverable 2


Total points available: 61

# Task 0: Setup

Begin by loading your data and the tidyverse package below:

**0.1: Load Packages**

Typically, R Packages are loaded in at the very beginning of the
analysis. If you later want to use other packages, please come back and
add them here:

``` r
library(tidyverse)
library(diversedata)
library(moderndive)

#--- Add any other packages below this line ---#
```

# Task 1: Your Research Questions

### 1.1: Write Research Questions (1 point)

First, write out the two research questions you defined in Milestone 1.
If you’d like to refine them, you can do so here and just write the new
question. This will guide your work through Milestone 2:

<!-------------------------- Start your work below ---------------------------->

Q1 (Primary): Is there a relationship between self-reported expertise
and money spent on equipment?

Q2 (Secondary): Does this relationship differ by home brew method?

<!----------------------------------------------------------------------------->

# Task 2: Summarizing Your Data

### 2.1: Summarize Over Levels of a Categorical Variable **(8 points)**

Use your `tidyverse` knowledge to create one table that calculates mean
of one numeric variable for each of the levels of another categorical
variable (for example, the mean age of each class in the titanic data).

Show the outputted table.

<!-------------------------- Start your work below ---------------------------->

Data Cleaning (This data is really strangely formatted, copy pasted from
last assignment, some new lines have been added for more data
cleaning.):

``` r
coffee <- read_csv("dat/coffeeCensus.csv") |>
  rename(
    age       = `What is your age?`,
    fav_drink = `What is your favorite coffee drink?`,
    expertise = `Lastly, how would you rate your own coffee expertise?`,
    fav_coffee = `Lastly, what was your favorite overall coffee?`
  )
```

    Rows: 4042 Columns: 113
    ── Column specification ────────────────────────────────────────────────────────
    Delimiter: ","
    chr (44): Submission ID, What is your age?, How many cups of coffee do you t...
    dbl (13): Lastly, how would you rate your own coffee expertise?, Coffee A - ...
    lgl (56): Where do you typically drink coffee? (At home), Where do you typic...

    ℹ Use `spec()` to retrieve the full column specification for this data.
    ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
spent_levels <- c("Less than $20", "$20-$50", "$50-$100", "$100-$300",
                "$300-$500", "$500-$1000", "More than $1,000")

tidy_coffee <- coffee |>

  #Selecting the rows needed while also renaming them
  select(
    id = `Submission ID`,
    expertise,
    spent = `Approximately how much have you spent on coffee equipment in the past 5 years?`,
    starts_with("How do you brew coffee at home? (")
  ) |>

  #The current data is in wide format, need to pivot longer to have brew method as a single variable not multiple columns
  pivot_longer(
    cols = starts_with("How do you brew coffee at home?"),
    names_to = "brew_method",
    names_prefix = "How do you brew coffee at home\\? ",
    values_to = "uses"
  ) |>

  #Filter for things where uses = TRUE to remove people who did not state their brew_method
  filter(uses) |>

  #Now remove the uses column for cleaner data
  select(-uses) |>

  
  filter(!is.na(spent), !is.na(expertise)) |>
  #This line was assisted by claude because I did not know how to format the regex
  mutate(brew_method = str_remove_all(brew_method, "^\\(|\\)$"), 
        #New addition, change spent to a factor
        spent = factor(spent, levels = spent_levels))

tidy_coffee <- tidy_coffee |>
  mutate(brew_method = case_when(
    brew_method == "Pod/capsule machine (e.g. Keurig/Nespresso)" ~ "Pod machine",
    brew_method == "Coffee brewing machine (e.g. Mr. Coffee)"   ~ "Drip machine",
    .default = brew_method   # leaves every other value as it is
  ))

person_level <- tidy_coffee |>
  distinct(id, expertise, spent) |>
  mutate(spent_rank = as.integer(spent))

head(tidy_coffee)
```

    # A tibble: 6 × 4
      id     expertise spent      brew_method 
      <chr>      <dbl> <fct>      <chr>       
    1 ylqbBg         8 $500-$1000 Pour over   
    2 ylqbBg         8 $500-$1000 French press
    3 ylqbBg         8 $500-$1000 Espresso    
    4 YZzBdN        10 $50-$100   Pour over   
    5 YZzBdN        10 $50-$100   Espresso    
    6 VZ17Z6         6 $100-$300  Pour over   

Finding the mean of expertise for each home brew method:

``` r
expertise_summary <- tidy_coffee |>
    group_by(brew_method) |>
    summarise(mean_expertise = mean(expertise, na.rm = TRUE))

expertise_summary
```

    # A tibble: 10 × 2
       brew_method                    mean_expertise
       <chr>                                   <dbl>
     1 Bean-to-cup machine                      5.66
     2 Coffee extract (e.g. Cometeer)           6.14
     3 Cold brew                                5.93
     4 Drip machine                             5.45
     5 Espresso                                 6.38
     6 French press                             5.96
     7 Instant coffee                           5.29
     8 Other                                    5.91
     9 Pod machine                              5.22
    10 Pour over                                6.28

<!----------------------------------------------------------------------------->

### 2.2: Plot Distributions (8 points)

- **2.2.1** Use `ggplot` to plot the distribution of one of the numeric
  variables in your tidied data set.

- **2.2.2** Use `ggplot` to create a visualization showing the relative
  proportions of each category/level for one of categorical variable in
  your tidied data set.

Clearly label the variable that is being plotted in each plot. Make sure
the output is as clear as possible, provide an English title along with
readable x and y column names

<!-------------------------- Start your work below ---------------------------->

``` r
tidy_coffee |>
  select(id, expertise, spent) |>
  distinct() |>
  ggplot(aes(expertise)) +
  geom_histogram(binwidth = 1) + 
  labs(title = "Distribution of Self-rated Expertise", x = "Self-rated expertise (1-10)", y = "Number of respondents")
```

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-4-1.png)

``` r
tidy_coffee |>
  select(id, expertise, spent) |>
  distinct() |>
  ggplot(aes(x = spent, y = after_stat(prop), group = 1)) +
  geom_bar() +
  labs(title = "Proportion of respondents by spending level", x = "Amount spent", y = "Proportion of respondents")
```

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-4-2.png)

<!----------------------------------------------------------------------------->

# Task 3: Exploring Relationships

### 3.1: Visualize Relationships **(12 points)**

Now, for *each* of your research questions, choose one Graphing Task.
Discuss the results (does this help answer your research question, or
point toward more things to further explore?).

Ensure that the output of each operation is printed!

Also make sure that you’re using `dplyr` and `ggplot2` rather than base
R. Outside of this project, you may find that you prefer using base R
functions for certain tasks, and that’s just fine! But part of this
project is for you to practice the tools we learned in class, which is
dplyr and ggplot2.

**Graphing Tasks:**

- G1. Create a graph of your choosing, make one of the axes logarithmic,
  and format the axes labels so that they are easier to read but still
  say what is being measured (log-scaled).

- G2. Make a graph where it makes sense to customize the alpha
  transparency.

- G3. Create a graph that has at least two geom\_\* layers.

- G4. Create 3 histograms, with each histogram having different sized
  bins. Pick the “best” one and explain why it is the best.

- G5: Create a graph where you map the colour of a line/point/plot to
  the level of categorical variable, using a colourblind-friendly
  palette

- G6: Create a plot that involves facets (sub-panels)

All of your plots should follow the guidelines presented in class with
clear axis labels, titles, etc.

<!------------------------- Start your work below ----------------------------->

**Primary Question:**

Task: G2, G3

``` r
# Plot 1
person_level |>
  ggplot(aes(x = spent_rank, y = expertise)) +
  geom_boxplot(aes(group = spent_rank)) +
  geom_jitter(alpha = 0.2) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_x_continuous(breaks = 1:7, labels = spent_levels) +
  labs(
    title = "Self-rated Expertise by Coffee Equipment Spending",
    x = "Spent on equipment in past 5 years",
    y = "Self-rated expertise (1-10)"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
```

    `geom_smooth()` using formula = 'y ~ x'

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-5-1.png)

Discussion: There is a clear upward trend. Expertise rises as overall
spending on equipment in the past 5 years increases.

**Secondary Question:**

Task: G6

``` r
# Plot 2
coffee_ranked <- tidy_coffee |>
  mutate(spent_rank = as.integer(spent))

coffee_ranked |>
  ggplot(aes(x = spent_rank, y = expertise)) +
  geom_boxplot(aes(group = spent_rank)) +
  geom_jitter(alpha = 0.1) +
  geom_smooth(method = "lm", se = TRUE) +
  facet_wrap(~ brew_method) +
  scale_x_continuous(breaks = 1:7, labels = spent_levels) +
  labs(
    title = "Expertise vs. Equipment Spending, by Home Brew Method",
    x = "Spent on equipment in past 5 years",
    y = "Self-rated expertise (1-10)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7))
```

    `geom_smooth()` using formula = 'y ~ x'

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-6-1.png)

Discussion: All graphs in this plot also have a clear upwards trend.
What is more interesting, however, is that people tend to spend much
more money when their home brew method is espresso or pour over.
Specifically for espresso, the majority of its points sit at
\$500-\$1000, or above \$1000. However, the slope in each graph seems to
be roughly the same, indicating that there is not a difference for each
homebrew method.

<!----------------------------------------------------------------------------->

### 3.2: Fit a Model **(3 points)**

Fit a linear model or run a hypothesis test that provides insight on
this variable with respect to the research question. Store the model
object as a variable, and print its output to screen.

<!-------------------------- Start your work below ---------------------------->

Q1 hypotheses:

H0: There is no linear relationship between money spent on coffee
equipment in the past 5 years and self-rated expertise (the slope of
spent_rank is 0).

HA: There is a linear relationship between money spent on coffee
equipment in the past 5 years and self-rated expertise (the slope of
spent_rank is not 0).

``` r
model_q1 <- lm(expertise ~ spent_rank, data = person_level)
model_q1
```

    Call:
    lm(formula = expertise ~ spent_rank, data = person_level)

    Coefficients:
    (Intercept)   spent_rank  
         3.5170       0.4754  

I chose to model the primary question. I did this because there seemed
to be a clearer relationship from the graph that I made for the primary
question.

<!----------------------------------------------------------------------------->

### 3.3: Investigate Your Model (3 points)

Produce something relevant from your fitted model: either predictions on
Y, or a single value like a regression coefficient or a p-value.

- Be sure to indicate in writing what you chose to produce.
- Your code should either output a tibble (in which case you should
  indicate the column that contains the thing you’re looking for), or
  the thing you’re looking for itself.
- Obtain your results using the `moderndive` package we have used in
  class.

<!-------------------------- Start your work below ---------------------------->

``` r
get_regression_table(model_q1)
```

    # A tibble: 2 × 7
      term       estimate std_error statistic p_value lower_ci upper_ci
      <chr>         <dbl>     <dbl>     <dbl>   <dbl>    <dbl>    <dbl>
    1 intercept     3.52      0.088      39.8       0    3.34     3.69 
    2 spent_rank    0.475     0.017      28.0       0    0.442    0.509

The model has an intercept of 3.52 (estimate column) and spent_rank has
a coefficient of .475 (estimate column). This means that when spent_rank
= 0 (this is not a real spending bracket so the intercept has no
practical meaning) expertise = 3.52. The .475 means that for every one
bracket increase in spent_rank, predicted expertise increases by .475.
The p_value for spent_rank is \< 0.001, which is less than 0.05. So we
reject the null hypothesis.

<!----------------------------------------------------------------------------->

# Task 4: Reading and writing data

Get set up for this exercise by making a folder called `output` in the
top level of your project folder / repository. You’ll be saving things
there.

### 4.1 Output Using `here()` (3 points)

Take a summary table that you made from Task 2.1, and write it as a csv
file in your `output` folder. Use the `here::here()` function.

- **Robustness criteria**: You should be able to move your Mini Project
  repository / project folder to some other location on your computer,
  or move this very `.qmd` file to another location within your project
  repository / folder, and your code should still work.
- **Reproducibility criteria**: You should be able to delete the csv
  file, and remake it simply by rendering this `.qmd` file.

<!-------------------------- Start your work below ---------------------------->

``` r
write_csv(expertise_summary, here::here("output", "expertise_summary.csv"))
```

<!----------------------------------------------------------------------------->

### 4.2 Input Using `here()` (3 points)

Write your model object from Task 3.2 to an R binary file (an RDS), and
load it again. Be sure to save the binary file in your `output` folder.
Use the functions `saveRDS()` and `readRDS()`.

- The same robustness and reproducibility criteria as in 4.1 apply here.

<!-------------------------- Start your work below ---------------------------->

``` r
saveRDS(model_q1, here::here("output", "model_q1.rds"))

model_q1_loaded <- readRDS(here::here("output", "model_q1.rds"))
model_q1_loaded
```

    Call:
    lm(formula = expertise ~ spent_rank, data = person_level)

    Coefficients:
    (Intercept)   spent_rank  
         3.5170       0.4754  

<!----------------------------------------------------------------------------->

# Task 5: Tidy Your Submission Overall

Check over your document and GitHub repository for the following:

### 5.1: Coherence **(2 points)**

The document should read sensibly from top to bottom, with no major
continuity errors. An example of a major continuity error is having a
data set listed for Task 3 that is not part of one of the data sets
listed in Task 1.

### 5.2: Error-free code **(2 points)**

For full marks, all code in the document should run without error and be
completely reproducible.

### 5.3 README **(6 points)**

There should be a file named `README.md` at the top level of your
repository. Its contents should automatically appear when you visit the
repository on GitHub.

Minimum contents of the README file:

- In a sentence or two, explains what this repository is, so that
  future-you or someone else stumbling on your repository can be
  oriented to the repository.
- List the files/folders contained in the repository
- In a sentence or two, briefly explains how to engage with the
  repository. You can assume the person reading knows the material from
  CSI 2300. Basically, if a visitor to your repository wants to explore
  your project, what should they know? How can they reproduce your
  report?

### 5.4 Generative AI Disclosure **(3 points)**

In this course, Generative AI can be used in the following ways:

- to clarify concepts discussed in class

- as an “advanced search engine” (i.e., searching error codes)

- debugging code that students wrote and attempted to debug on their own

Generative AI **CANNOT** be used to generate text or code (including
comments) from scratch.

Any use of Generative AI must be disclosed.

**To disclose your use, please copy and paste the following template
into the README of your GitHub Repository and fill out the relevant
details** \[in square brackets\]. BE SPECIFIC. Saying you used it to
debug your code is not enough. Explicitly describe where you got stuck

Here is an example of a specific, explicit debug:

> “I had the error `attempt to apply non-function` after running my
> code. I used Claude to help me identify that this error was due to me
> attempting to multiply two numbers together without the use of a `*`,
> i.e. `(2)(3)` instead of `2*3`.”

``` markdown

## Generative AI Statement 

Generative AI (Claude] was used to help me complete  this assignment in the following ways. 

1. Debugging a boxplot that wasn't splitting by group.

...

I affirm that Generative AI was not used to generate text, code, or comments for 
my assessments. 
```

If you did not use Generative AI, please include the following in your
README:

``` markdown

## Generative AI Statement 

Generative AI was not used in any way throughout this assignment.
```

Assessments suspected of having AI-generated text and/or code, or
assignments where the Generative AI use was not disclosed, will be
flagged and temporarily assigned a grade of zero. Students will be
required to meet with the instructor to receive a grade.

### 5.5 Output **(4 points)**

All output on GitHub is readable, recent and relevant:

- All `.qmd` files have been rendered to their output `.md` files.
- All rendered `.md` files are viewable without errors on Github.
  Examples of errors: Missing plots, “Sorry about that, but we can’t
  show files that are this big right now” messages, error messages from
  broken R code
- All of these output files are up-to-date – that is, they haven’t
  fallen behind after the source (`.qmd`) files have been updated.
- There should be no relic output files. For example, if you were
  rendering a `.qmd` to `.html`, but then changed the output to be only
  a markdown file, then the `.html` file is a relic and should be
  deleted.

# Step 4: Submission

### 4.1: Tag a Release **(1 point)**

To submit this milestone, tag a release on GitHub and submit the link to
Canvas.
