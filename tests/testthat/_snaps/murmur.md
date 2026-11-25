# hashing validates its inputs in C

    Code
      list_to_hash(list(1:3), 8, FALSE, "no")
    Condition
      Error in `list_to_hash()`:
      ! Every element of `tokens` must be a character vector.

---

    Code
      list_to_hash(list(factor("a")), 8, FALSE, "no")
    Condition
      Error in `list_to_hash()`:
      ! Every element of `tokens` must be a character vector.

---

    Code
      list_to_hash(list("a"), 3e+09, FALSE, "no")
    Condition
      Warning in `list_to_hash()`:
      NAs introduced by coercion to integer range
      Error in `list_to_hash()`:
      ! `n` must be a positive integer.

