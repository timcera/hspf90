!
!     common block to store variables to be output with next message

COMMON/chmsg/icnt, imsvl, rcnt, rmsvl, datim, ccnt
INTEGER :: icnt, imsvl(mxmsi), rcnt, datim(5), ccnt
REAL :: rmsvl(mxmsr)

COMMON/chmsgc/cmsvl
CHARACTER(LEN=1) :: cmsvl(mxmsc)
