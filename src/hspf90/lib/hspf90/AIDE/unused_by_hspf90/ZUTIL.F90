! SUBROUTINE zprtmn was moved from '../ZUTIL.F90'
SUBROUTINE zprtmn(Expfl)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write menu text to file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Expfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  EXPFL  - Fortran unit number of file to write to

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, ZMnnli
      WRITE(Expfl, 99001) ZMntxt(i)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(1X, a78)
   END DO

END SUBROUTINE zprtmn
