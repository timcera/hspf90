!     + + + PARAMETERS + + +

INTEGER :: aiknt, arknt, acknt, aclong
PARAMETER(aiknt=19, arknt=8, acknt=7, aclong=92)

!     numeric values
COMMON/atribn/aindx, arndx, acndx, aclen, aival, arval, &
   aver, aimx, armx, acmx

INTEGER :: aindx(aiknt), arndx(arknt), acndx(acknt), aclen(acknt), &
           aival(aiknt), aver, aimx, armx, acmx
REAL :: arval(arknt)

!     character values
COMMON/atribc/ainame, arname, acname, acval

CHARACTER(LEN=1) :: ainame(6, aiknt), arname(6, arknt), acname(6, acknt), &
                    acval(aclong)
