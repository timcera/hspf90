SUBROUTINE zcatlg(Ifltab, Icunit, Inunit, Cinstr, Ibeg, Ilen, Labrev, Ldosrt, Norecs)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Icunit
   INTEGER, INTENT(INOUT) :: Inunit
   CHARACTER(*) :: Cinstr
   INTEGER, INTENT(IN) :: Ibeg
   INTEGER, INTENT(IN) :: Ilen
   LOGICAL, INTENT(INOUT) :: Labrev
   LOGICAL, INTENT(INOUT) :: Ldosrt
   INTEGER(KIND=INT32), INTENT(INOUT) :: Norecs
   !
   ! Local variable declarations
   !
   INTEGER :: iend
   LOGICAL :: lcdcat
   EXTERNAL zcat
   !
   ! End of declarations
   !

   !     SUBROUTINE ZCATL6 (IFLTAB, ICUNIT, INUNIT, CINSTR, IBEG, ILEN,
   !    *  LABREV, LDOSRT, NORECS)

   !     Substituted by subroutine ZCAT

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   IF (Ilen > Ibeg) THEN
      iend = Ibeg + Ilen - 1
      CALL zcat(Ifltab, Icunit, 0, Inunit, Cinstr(Ibeg:iend), Labrev, Ldosrt, lcdcat, Norecs)
   ELSE
      CALL zcat(Ifltab, Icunit, 0, Inunit, " ", Labrev, Ldosrt, lcdcat, Norecs)
   END IF

END SUBROUTINE zcatlg
