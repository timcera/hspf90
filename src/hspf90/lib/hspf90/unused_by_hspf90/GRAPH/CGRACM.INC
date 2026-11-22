!

!     + + + PARAMETERS + + +
INTEGER(KIND=INT16) :: gradim
PARAMETER(gradim=3000)

COMMON/gracom/grasze, graary
INTEGER(KIND=INT32) :: grasze, graary(gradim)

SAVE/gracom/
