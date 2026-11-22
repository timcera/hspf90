!
!     + + + PARAMETERS + + +
INTEGER :: sacnmx
PARAMETER(sacnmx=10)

INTEGER :: saind(sacnmx), satyp(sacnmx), salen(sacnmx), &
           saimin(sacnmx), saimax(sacnmx), sabeg(sacnmx), sacond(sacnmx), saor(sacnmx)
CHARACTER(LEN=1) :: sanam(6, sacnmx)

EQUIVALENCE(sarmin, saimin), (sarmax, saimax)
REAL :: sarmin(sacnmx), sarmax(sacnmx)
