! SUBROUTINE glvini was moved from '../UTUPRM.F90'
SUBROUTINE glvini(Aprmgp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  initialize global values from message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Aprmgp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  APRMGP - Group containing global values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aprmcl, cont, flen, i, icnt, init, ipos, len
   CHARACTER(1), DIMENSION(64) :: buf1
   CHARACTER(64) :: buff
   CHARACTER(8) :: gloid
   INTEGER, DIMENSION(3) :: itmp, mult
   INTEGER, DIMENSION(64) :: ival
   CHARACTER(1), DIMENSION(512) :: strin1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(buff, buf1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gstglv, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  global valid values
   aprmcl = 3
   init = 1
   ipos = 0
   icnt = 0
   Loop_1_1: DO
      len = 64
      CALL wmsgtt(MESSFL, aprmcl, Aprmgp, init, len, buf1, cont)
      IF (init == 1) THEN
         !        header info
         READ(buff, 99001) gloid, flen, mult

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(a8, i4, 4X, 3I8)
         init = 0
      ELSE
         icnt = icnt + 1
         DO i = 1, flen
            ipos = ipos + 1
            strin1(ipos) = buff(i:i)
         END DO
         READ(buff, 99002) itmp
         99002 FORMAT(16X, 3I8)
         ival(icnt) = (itmp(1) * mult(1)) + (itmp(2) * mult(2)) + (itmp(3) * mult(3))
      END IF
      IF (cont/=1) THEN

         CALL gstglv(gloid, flen, ipos, strin1, icnt, ival)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE glvini
