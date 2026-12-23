> [!WARNING]
> **This repository is archived and no longer maintained.** It is kept for reference only.
>
> Most of it dates from 2018 and 2019, and many documents do not run on current package versions. Several also contain mistakes, so please check any method before reusing it:
>
> - **KS test:** the `alternative` argument is misspelled in one function and silently ignored, and the Theater example is no longer significant when the dataset's `usd_pledged_real` column is used.
> - **Logistic regression:** cutoffs are chosen on the test data, and the final confusion matrix scores a different model from the one named.
> - **Tree models:** probability cutoffs are applied to class labels, so they have no effect.
> - **Python basics:** the "clumsiness" step in the random walk never runs, so the published probability is too high.
> - **EDA in R:** campaign goals in euros are labelled as US dollars.
> - **Prophet:** in a re-check with similar price data, the forecast did worse than simply repeating the last known price.
>
> The logistic regression and KS test documents also download and run code with certificate checks turned off. Please do not run them as they are. One conference folder lists outdated packages with known security vulnerabilities.
>
> Copied sections with unclear licensing have been removed; see the [conference notes](conferences/README.md) for links to the originals. Third-party material that remains, including the datasets used in the tutorials, belongs to its original authors and stays under their terms.
>
> Thank you to everyone who starred, forked, and contributed.

## Introduction

Welcome! The purpose of this repository is to serve as stockpile of statistical methods, modeling techniques, and data science tools. The content itself includes everything from educational vignettes on specific topics, to tailored functions and modeling pipelines built to enhance and optimize analyses, to notes and code from various data science conferences, to general data science utilities.

Note: GitHub often has trouble rendering larger .ipynb files in particular. If you find that you are unable to view one of the jupyter notebooks linked below, I recommend copy and pasting the result into [jupyter's nbviewer](https://nbviewer.jupyter.org/). Note that if you want to ensure that you are viewing the most up-to-date version of the notebook with nbviewer, you should add `?flush_cache=true` to the end of the generated URL [as is described here](https://stackoverflow.com/questions/29034001/i-updated-my-ipython-notebook-gist-but-why-didnt-nbviewer-update); otherwise, your link risks being slightly out-of-date.

## Table of Contents

1. Playground and Basics
    1. [Rough Notes from ISLR Exercises -- R](https://github.com/pmaji/data-science-toolkit/blob/master/playground-and-basics/r_basic_data_science.md)
    2. [Rough Notes from Python Data Scientist Track -- Python](https://github.com/pmaji/data-science-toolkit/blob/master/playground-and-basics/python_basic_data_science.ipynb)
2. Exploratory Data Analysis (EDA) and Visualization
    1. [Practical Data Visualization with Python (Full Course) -- Python](https://github.com/pmaji/practical-python-data-viz-guide)
    2. [EDA and Basic Viz. -- R](https://github.com/pmaji/stats-and-modeling/blob/master/eda-and-visualization/eda_and_visualization.md)
    3. [Visualizing Geographic Data -- Python](https://github.com/pmaji/data-science-toolkit/blob/master/eda-and-visualization/geo_mapping_viz.ipynb)
    4. [Radar Charts -- Python](https://nbviewer.jupyter.org/github/pmaji/data-science-toolkit/blob/master/eda-and-visualization/radar_charts.ipynb?flush_cache=true)
3. Hypothesis Testing
    1. [Kolmogorov-Smirnov Test (KS Test) -- R](https://github.com/pmaji/stats-and-modeling/blob/master/hypothesis-tests/ks_test.md)
    2. [Useful Hypothesis Testing Functions -- R](https://github.com/pmaji/stats-and-modeling/blob/master/hypothesis-tests/useful_hyp_test_functions.R)
4. Classification
    1. [Logistic Regression (Ridge and Lasso Methods Included) -- R](https://github.com/pmaji/stats-and-modeling/blob/master/classification/logit/logistic_regression.md)
    2. [Useful Classification Functions -- R](https://github.com/pmaji/stats-and-modeling/blob/master/classification/useful_classification_functions.R)
    3. [Basic Tree Models -- R](https://github.com/pmaji/stats-and-modeling/blob/master/classification/tree-methods/tree_methods.md)
    4. [KNN -- R](https://github.com/pmaji/data-science-toolkit/tree/master/classification/knn)
5. Regression
    1. [Linear Regression -- Python](https://github.com/pmaji/data-science-toolkit/blob/master/regression/linear_regression.ipynb)
6. Time Series 
    1. [Time Series Forecasting with Facebook's Prophet Package -- Python](https://github.com/pmaji/data-science-toolkit/blob/master/time-series/forecasting_with_prophet.ipynb)
7. Notes and Material from Data Science Conferences
    1. [PyData 2018 DC Conference (Notes and Tutorial Code) -- Python](https://github.com/pmaji/data-science-toolkit/blob/master/conferences/py_data_dc_2018/pydata_conference_notes.ipynb)
    2. [Max Khun / RStudio Supervised Learning 2019 DC Conference -- R](https://github.com/pmaji/data-science-toolkit/tree/master/conferences/rstudio_supervised_learning_dc_2019)
    3. [PyCon 2019 Conference (Notes and Session Code) -- Python](https://github.com/pmaji/data-science-toolkit/tree/master/conferences/pycon_2019)
8. Utilities
    1. [HTML File Appender (Using Beautiful Soup) -- Python](https://github.com/pmaji/data-science-toolkit/blob/master/utilities/html_file_appender_bs4.ipynb)
