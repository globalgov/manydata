# Extending codes

These functions use text embeddings and multinomial logistic regression
to suggest missing codes or flag potentially incorrect codes based on
text data. They require a vector of text (e.g., titles or descriptions)
and a corresponding vector of categorical codes, with `NA` or empty
strings indicating missing codes to be inferred. The functions train a
multinomial logistic regression model using `glmnet` on the text
embeddings of the entries with known codes, and then predict codes for
the entries with missing codes. The functions also validate the model's
performance on a holdout set and report per-class precision, recall, and
F1-score. If no missing codes are present, the functions instead check
existing codes for potential mismatches and report them.

`code_extend()` is the main function, and the `embedding` argument
chooses how the text is embedded. `code_extend_dfm()` and
`code_extend_bert()` can also be called directly.

## Usage

``` r
code_extend(
  titles,
  var,
  embedding = c("dfm", "bert", "glove"),
  req_f1 = 0.8,
  rarity_threshold = 8,
  emb_texts
)

code_extend_dfm(titles, var, req_f1 = 0.8, rarity_threshold = 8)

code_extend_bert(titles, var, req_f1 = 0.8, rarity_threshold = 8, emb_texts)
```

## Arguments

- titles:

  A character vector of text entries (e.g., titles or descriptions).

- var:

  A character vector of (categorical) codes that might be coded from the
  titles or texts. Entries with missing codes should be `NA_character_`
  or empty strings. The function will suggest codes for these entries.
  If no missing codes are present, the function will check existing
  codes for potential mismatches.

- embedding:

  How the text should be embedded before training the model. One of
  "dfm" (default), "bert", or "glove" (no longer available). See the
  sections below for more details.

- req_f1:

  The required macro-F1 score on the validation set before proceeding
  with inference. Default is 0.80.

- rarity_threshold:

  Minimum number of occurrences for a code to be included in training.
  Codes with fewer occurrences are excluded from training to ensure
  sufficient data for learning. Default is 8.

- emb_texts:

  For `embedding = "bert"` or `code_extend_bert()`, pre-computed
  embeddings from `text::textEmbed()`. This avoids re-computing
  embeddings if they have already been computed. Any model can be used
  to compute them, e.g. "sentence-transformers/all-MiniLM-L6-v2", but it
  should produce sentence-level embeddings.

## Value

A list with the per-class precision, recall, and F1-score on the
validation set (`per_class_metrics`), and a tibble of either the
suggested codes for entries with missing codes (`suggestions`) or, if
there are no missing codes, the entries where the current code differs
from the model's suggestion (`potential_mismatches`). With the "dfm"
embedding, `NULL` is returned if no model reaches the required macro-F1
score.

## DFM

`embedding = "dfm"` (the default) or `code_extend_dfm()` represents each
text by its row in a document-feature matrix with tf-idf weights,
constructed using the `{quanteda}` package. The matrix is built from the
input text only, so this option is quick and requires no other input. It
works well for short texts such as titles, where the presence of
particular words is informative about the code.

## BERT

`embedding = "bert"` or `code_extend_bert()` uses pre-trained sentence
embeddings (from the BERT family of models), as returned by
`text::textEmbed()` and passed to the `emb_texts` argument. These
embeddings draw on knowledge from outside the input text, and so can
recognise similar meanings expressed in different words, but they must
be computed by the user beforehand, which requires the `{text}` package
and a Python installation.

## GloVe

`embedding = "glove"` or
[`code_extend_glove()`](https://www.manydata.ch/reference/defunct.md)
trained GloVe word embeddings on the input text using the `{text2vec}`
package. This option is no longer available since v1.2.0, because
`{text2vec}` depends on packages scheduled for archival from CRAN. GloVe
embeddings also need a large corpus to train on, and on short texts such
as titles they performed less well than the DFM embedding in our tests
(a mean macro-F1 of 0.68 against 0.79 on the `emperors` example). Please
use `embedding = "dfm"` instead.

## Examples

``` r
titles <- paste(emperors$Wikipedia$CityBirth,
                emperors$Wikipedia$ProvinceBirth,
                emperors$Wikipedia$Rise,
                emperors$Wikipedia$Dynasty,
                emperors$Wikipedia$Cause)
var <- emperors$Wikipedia$Killer
var[var=="Unknown"] <- NA
var[var %in% c("Senate","Court Officials","Opposing Army")] <- "Enemies"
var[var %in% c("Fire","Lightning","Aneurism","Heart Failure")] <- "God"
var[var %in% c("Wife","Usurper","Praetorian Guard","Own Army")] <- "Friends"
code_extend(titles, var, embedding = "dfm", req_f1 = 0.6)
#> ℹ Found 6 missing codes to infer.
#> ℹ Removing rare codes (< 8): God
#> ℹ Training glmnet with 'logscaled' weights.
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> Warning: one multinomial or binomial class has fewer than 8  observations; dangerous ground
#> ✔ Model trained with 'logscaled' weights.
#> ℹ Validating on 13 observations.
#> ℹ Macro-F1 = 0.854 with 'logscaled' weights.
#> ✔ Best model found. Macro-F1 = 0.854 with 'logscaled' weights.
#> ℹ Proceeding with inference on missing codes.
#> ✔ Predicted 6 missing codes.
#> $per_class_metrics
#>                      Precision Recall        F1
#> Class: Disease             1.0    1.0 1.0000000
#> Class: Enemies             1.0    1.0 1.0000000
#> Class: Friends             0.6    1.0 0.7500000
#> Class: Other Emperor       1.0    0.5 0.6666667
#> 
#> $suggestions
#> # A tibble: 6 × 3
#>   title                                                   suggestion probability
#>   <chr>                                                   <chr>            <dbl>
#> 1 Dardania Moesia Appointment by Emperor Constantinian N… Disease          0.904
#> 2 Milan Italia Birthright Valentinian Suicide             Enemies          0.701
#> 3 NA Moesia Seized Power Constantinian Unknown            Other Emp…       0.629
#> 4 NA NA NA NA NA                                          Other Emp…       0.558
#> 5 Sirmium Pannonia Birthright Gordian Unknown             Other Emp…       0.471
#> 6 NA Unknown Birthright Gordian Unknown                   Other Emp…       0.386
#> 
```
