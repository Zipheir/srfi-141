(module srfi-141
  (ceiling/ ceiling-quotient ceiling-remainder
   floor/ floor-quotient floor-remainder
   truncate/ truncate-quotient truncate-remainder
   round/ round-quotient round-remainder
   euclidean/ euclidean-quotient euclidean-remainder
   balanced/ balanced-quotient balanced-remainder)

  (import (except (scheme base) floor/
                                floor-quotient
                                floor-remainder
                                truncate/
                                truncate-quotient
                                truncate-remainder)
          (only (chicken base) receive)
          (chicken condition)
          (chicken platform)
          (chicken type))

  (register-feature! 'srfi-141)

  (include "exceptions.scm")
  (include "srfi-141-impl.scm")
)
