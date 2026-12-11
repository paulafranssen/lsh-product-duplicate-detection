# lsh-product-duplicate-detection
# Scalable Product Duplicate Detection with LSH

Code for the paper "Scalable Product Duplicate Detection with LSH on
Character Shingles". It finds duplicate TV product descriptions from
four web shops. Titles are cleaned and represented as character
5-shingles, compressed with MinHash, and Locality-Sensitive Hashing
(LSH) selects candidate pairs, which reduces the number of comparisons.
The candidates are classified with a model-code rule and a logistic
regression.

## Code structure (lsh_duplicate_detection.R)
1. Data loading and cleaning of the titles
2. 5-shingles and removal of very common shingles
3. MinHash signatures (120 hash functions)
4. LSH banding (function `lsh_candidates`)
5. Features and duplicate classification (code rule, logistic regression)
6. Bootstrap evaluation (10 bootstraps), table and figure export

## How to use
1. Download the data set from
   https://personal.eur.nl/frasincar/datasets/TVs-all-merged.zip and
   unzip it, so that `TVs-all-merged.json` is in your working directory.
2. Install the package: `install.packages("jsonlite")`
3. Run the script in R from top to bottom.

The script prints the summary table (PQ, PC, F1*, F1 per b/r setting)
and writes `fig_results.pdf` (the figure) and `table_rows.tex` (the
appendix table rows) to the working directory.
