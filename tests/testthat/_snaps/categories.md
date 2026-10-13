# default neutral categories are the middle one or two

    Code
      resolve_neutral_categories(7, 1)
    Condition
      Error:
      ! neutral_categories must be consecutive categories between 2 and 6 (n_categories - 1), for example 4.

# users can choose the favoured categories

    Code
      make_bias_profile(7, favoured_categories = 8)
    Condition
      Error:
      ! favoured_categories must be distinct categories from 1 to 7.

---

    Code
      make_bias_profile(7, favoured_categories = 1:2, favoured_probs = c(0.7, 0.7))
    Condition
      Error:
      ! favoured_probs must sum to at most 1.

