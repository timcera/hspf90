!     SUBROUTINE ZGTPF6 (IFLTAB, CPATH, NPATH, NORD, NCURVE, IHORIZ,

!    * C1UNIT, C2UNIT, C1TYPE, C2TYPE, CLABEL, KLABEL, NLABEL, IBUFF,
!    * KBUFF, NBUFF, VALUES, KVALS, NVALS, ISTAT)

SUBROUTINE zgtpfd(Ifltab, Cpath, Npath, Nord, Ncurve, Ihoriz, C1unit, C2unit, C1type, C2type, &
      & Clabel, Klabel, Nlabel, Ibuff, Kbuff, Nbuff, Values, Kvals, Nvals, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(INOUT) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(INOUT) :: Nord
   INTEGER, INTENT(IN) :: Ncurve
   INTEGER, INTENT(INOUT) :: Ihoriz
   CHARACTER(*), INTENT(INOUT) :: C1unit
   CHARACTER(*), INTENT(INOUT) :: C2unit
   CHARACTER(*), INTENT(INOUT) :: C1type
   CHARACTER(*), INTENT(INOUT) :: C2type
   CHARACTER(*), INTENT(INOUT), DIMENSION(*) :: Clabel
   INTEGER, INTENT(INOUT) :: Klabel
   INTEGER, INTENT(OUT) :: Nlabel
   INTEGER, INTENT(INOUT) :: Ibuff
   INTEGER, INTENT(INOUT) :: Kbuff
   INTEGER, INTENT(INOUT) :: Nbuff
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Kvals
   INTEGER, INTENT(INOUT) :: Nvals
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: iuhead
   LOGICAL :: label
   INTEGER :: nuhead
   EXTERNAL zrpd
   !
   ! End of declarations
   !

   !     Replaced by ZRPD

   !     INTEGER*6 IFLTAB(*), IUHEAD
   !     INTEGER IFLTAB(*)

   CALL zrpd(Ifltab, Cpath(1:Npath), Nord, Ncurve, Ihoriz, C1unit, C1type, C2unit, C2type, Values, &
         & Kvals, Nvals, Clabel, Klabel, label, iuhead, 0, nuhead, Istat)

   IF (Istat == 0) THEN
      IF (label) THEN
         Nlabel = Ncurve
      ELSE
         Nlabel = 0
      END IF

   END IF
   !     ------------------------------------------------------------------

END SUBROUTINE zgtpfd
