# summary

    Code
      summary(res)
    Message
      Fuzzed 2 functions on 2 inputs:
    Output
      
      Unique messages (use `show = "all"` to see the complete list):
         num  res   msg
           1  WARN  argument is not numeric or logical: returning NA
      
      [ FAIL 0 | WARN 1 | SKIP 2 | OK 1 ]

---

    Code
      summary(res, show = c("ok", "skip", "skip", "ok"))
    Message
      Fuzzed 2 functions on 2 inputs:
    Output
      
      Unique messages (use `show = "all"` to see the complete list):
         num  res   msg
           2  SKIP  Doesn't accept arguments
      
      [ FAIL 0 | WARN 1 | SKIP 2 | OK 1 ]

---

    Code
      summary(res, show = "all")
    Message
      Fuzzed 2 functions on 2 inputs:
    Output
      
      Unique messages:
         num  res   msg
           1  WARN  argument is not numeric or logical: returning NA
           2  SKIP  Doesn't accept arguments
      
      [ FAIL 0 | WARN 1 | SKIP 2 | OK 1 ]

---

    Code
      summary(res, show = "none")
    Message
      Fuzzed 2 functions on 2 inputs:
    Output
      
      [ FAIL 0 | WARN 1 | SKIP 2 | OK 1 ]

---

    Code
      summary(res)
    Message
      Fuzzed 2 functions on 1 input:
    Output
      
      [ FAIL 0 | WARN 0 | SKIP 1 | OK 1 ]

---

    Code
      summary(res, show = list())
    Condition
      Error in `summary.cbtf()`:
      ! `show` should be of class <character>

# print

    Code
      print(res)
    Message
      v    You didn't get caught by the fuzz!
    Output
      
       [ FAIL 0 | WARN 0 | SKIP 0 | OK 2 ] 

---

    Code
      print(res, group = "function", show = "all")
    Message
      v    You didn't get caught by the fuzz!
      
      -- Function `list`: 
    Output
         OK                                 | NA
         OK                                 | c(1, 2, 3)
      
       [ FAIL 0 | WARN 0 | SKIP 0 | OK 2 ] 

---

    Code
      print(res)
    Message
      x      CAUGHT BY THE FUZZ!    
      
      -- Test input [[2]]: 1:3, NA 
    Output
         median  FAIL  missing value where TRUE/FALSE needed
      
       [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res, show = "all")
    Message
      x      CAUGHT BY THE FUZZ!    
      
      -- Test input [[1]]: NA, TRUE 
    Output
           list    OK  
         median    OK  
       Sys.Date  SKIP  Doesn't accept arguments
    Message
      
      -- Test input [[2]]: 1:3, NA 
    Output
           list    OK  
         median  FAIL  missing value where TRUE/FALSE needed
       Sys.Date  SKIP  Doesn't accept arguments
      
       [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res, show = "skip")
    Message
      x      CAUGHT BY THE FUZZ!    
      
      -- Test input [[1]]: NA, TRUE 
    Output
       Sys.Date  SKIP  Doesn't accept arguments
    Message
      
      -- Test input [[2]]: 1:3, NA 
    Output
       Sys.Date  SKIP  Doesn't accept arguments
      
       [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res, show = "none")
    Output
      [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res, group = "function", show = "all")
    Message
      x      CAUGHT BY THE FUZZ!    
      
      -- Function `list`: 
    Output
         OK                                 | NA, TRUE
         OK                                 | 1:3, NA
    Message
      
      -- Function `median`: 
    Output
         OK                                        | NA, TRUE
       FAIL  missing value where TRUE/FALSE needed | 1:3, NA
    Message
      
      -- Function `Sys.Date`: 
    Output
       SKIP  Doesn't accept arguments       | NA, TRUE
       SKIP  Doesn't accept arguments       | 1:3, NA
      
       [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res, group = "function", hide_what = TRUE)
    Message
      x      CAUGHT BY THE FUZZ!    
      
      -- Function `median`: 
    Output
       FAIL  missing value where TRUE/FALSE needed
      
       [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res)
    Message
      ✖  🚨   CAUGHT BY THE FUZZ!   🚨
      
      ── Test input [[2]]: 1:3, NA 
    Output
         median  FAIL  missing value where TRUE/FALSE needed
      
       [ FAIL 1 | WARN 0 | SKIP 2 | OK 3 ] 

---

    Code
      print(res, show = NA)
    Condition
      Error in `print.cbtf()`:
      ! `show` should be of class <character>

---

    Code
      print(res, group = 1)
    Condition
      Error in `print.cbtf()`:
      ! `group` should be of class <character>

---

    Code
      print(res, group = c("a", "b"))
    Condition
      Error in `print.cbtf()`:
      ! `group` should be a single <character> value

---

    Code
      print(res, group = "bad")
    Condition
      Error in `print.cbtf()`:
      ! `group` should be one of "input" or "function"

---

    Code
      print(res, group = "function", hide_what = NA)
    Message
      x      CAUGHT BY THE FUZZ!    
    Condition
      Error in `print.cbtf()`:
      ! `hide_what` should be of class <logical>

---

    Code
      print(res, group = "function", hide_what = c(TRUE, FALSE))
    Message
      x      CAUGHT BY THE FUZZ!    
    Condition
      Error in `print.cbtf()`:
      ! `hide_what` should be a single <logical> value

# subset

    Code
      subset(res, msg_patterns = 123)
    Condition
      Error in `subset.cbtf()`:
      ! `msg_patterns` should be of class <character> or NULL

---

    Code
      subset(res, fun_patterns = 123)
    Condition
      Error in `subset.cbtf()`:
      ! `fun_patterns` should be of class <character> or NULL

