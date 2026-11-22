!     from CMPAD.INC
!     scratch pad is the entire common block
INTEGER, PARAMETER :: scrsiz = 518000, scrsz2 = 259000
!
INTEGER :: ipad(scrsiz)
REAL :: pad(scrsiz)
REAL(KIND=REAL64) :: dppad(scrsz2)
!
EQUIVALENCE(asvec(1), ipad(1)), (asvec(1), pad(1)), (asvec(1), dppad(1))
