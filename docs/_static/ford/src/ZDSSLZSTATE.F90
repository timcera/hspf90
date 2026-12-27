MODULE hec_zdsslz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     DSS Logical variables common block
   LOGICAL :: ldelet, ldunit, lexcl, lwlock, lfdate, lintab, ltscmp
   LOGICAL :: lread, lwrite, lszset, lstabl, lundel, lbwrit, lprotc
   LOGICAL :: lsqsta, lcatst, lreado, lcofil, ltol
   REAL :: tol

   !     ---------------------------------------
   DATA LRead/.FALSE./

   DATA LWrite/.FALSE./

   DATA LUndel/.FALSE./

   DATA LExcl/.FALSE./

   DATA LWlock/.FALSE./

   DATA LProtc/.FALSE./

   DATA LReado/.FALSE./

   DATA LCofil/.FALSE./

   DATA LTol/.FALSE./

   DATA LDunit/.FALSE./

   DATA LSzset/.FALSE./

   DATA LStabl/.FALSE./

   DATA LTscmp/.FALSE./

   DATA LCatst/.FALSE./

   DATA LSqsta/.FALSE./

END MODULE hec_zdsslz_state
