# Shiny_Project ( ꈍ◡ꈍ)
Assignment 5 with Nova and Shaurya.
### A. What is DIG?
The DIG (Digitalis Investigation Group) Trial was a randomized, double-blind, 
multicenter trial with more than 300 centers in the United States and Canada 
participating. The purpose of the trial was to examine the safety and efficacy
of Digoxin in treating patients with congestive heart failure in sinus rhythm. 
Digitalis was introduced clinically more than 200 years ago and has since become
a commonly prescribed medication for the treatment of heart failure; however,
there was considerable uncertainty surrounding its safety and efficacy. Small
trials indicated that Digoxin alleviated some of the symptoms of heart failure,
prolonged exercise tolerance, and generally improved the quality of patients' lives. 
Unfortunately, these trials were generally small and although they did focus on 
the effect of treatment on patients’ relief from heart failure symptoms and 
quality of life, they failed to address the effect of treatment on cardiovascular
outcomes. Questions about the safety of Digoxin were also a concern. Digoxin
toxicity is uncommon in small trials with careful surveillance, however, the 
long-term effects of therapeutic levels of Digoxin were less clear.
### B. Dataset
The DIG dataset consists of baseline and outcome data from the main DIG trial. In the main
trial, heart failure patients meeting the eligibility criterion and whose ejection fraction was 45%
or less were randomized to receive either a placebo or digoxin. Outcomes assessed in the trial
included: cardiovascular mortality, hospitalization or death from worsening heart failure,
hospitalization due to other cardiovascular causes and hospitalization due to non-cardiovascular
causes.
### C. The Tabs
This project is organised across several pages as seen below:
##### 1. Introduction
Provides a brief overview of the project alongside an interactive table of the raw `DIG.df` dataset. Users can search, sort, paginate, and filter individual columns directly in the browser to inspect patient records and treatment groups.

##### 2. Univariate Analysis
Focuses on exploring one variable at a time (excluding patient `ID`s).
* **Summary Statistics:** Displays descriptive statistics (observations, missing values, mean, median, standard deviation, min, max) for numeric variables, or a frequency and percentage breakdown for categorical variables.
* **Plot:** Renders an interactive histogram for numeric variables or a bar chart for categorical variables.

##### 3. Multivariate Analysis
Explores relationships between any two selected variables (X and Y, excluding `ID`), with an optional third grouping variable (such as `TRTMT`, `SEX`, or `DEATH`).
* **Summary Statistics:** Automatically runs and displays the appropriate statistical test based on variable types:
  * *Numeric vs. Numeric:* Pearson correlation ($r$), $p$-value, and linear regression $R^2$.
  * *Categorical vs. Numeric:* One-Way ANOVA ($F$-statistic and $p$-value).
  * *Categorical vs. Categorical:* Chi-Squared test ($\chi^2$ statistic and $p$-value).
* **Plot:** Automatically adapts the visualization to the chosen variables:
  * *Numeric vs. Numeric:* Scatter plot with linear regression trend lines (split by group if selected).
  * *Categorical vs. Numeric:* Grouped boxplots (oriented vertically or horizontally depending on which axis is categorical).
  * *Categorical vs. Categorical:* Stacked proportion bar charts, faceted by the grouping variable when applicable
