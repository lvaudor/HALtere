test_that("tidy_frequency works", {
  mydf <- data.frame(txt="This is a text aimed at testing the mixr-related code in HALtere") %>%
  tidytext::unnest_tokens(word,txt)
  result=tidy_frequencies(mydf, word, min_freq=1)
  expect_equal(colnames(result),c("word","freq"))
})
