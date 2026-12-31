# two categories of one name are refused

    Code
      table_regression(fit)
    Condition
      Error in `table_regression()`:
      ! Two categories of the outcome are named "a".
      x A category takes the name of its column or of its level, its rank when it has none, and the table cannot tell these two apart.
      i Give each category its own name, as in `cbind(no = m - s, yes = s)`, and refit the model.

