MODULE hec_ptab_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   LOGICAL :: lcrgrn, ltktab, lfdupx, lcrt, lbatch

   CHARACTER(18) :: ccont1, contnt
   CHARACTER(5) :: cton
   CHARACTER(3) :: cbell, ctoff, canm, ctrmty, cprmp1

   INTEGER :: ipmax, ipcur, itblty

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA CTrmty/"???"/

   PUBLIC :: &
         ltktab, itblty
END MODULE hec_ptab_state
