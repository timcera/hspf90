SUBROUTINE zptpfd(Ifltab, Cpath, Npath, Nord, Ncurve, Ihoriz, C1unit, C2unit, C1type, C2type, &
      & Clabel, Klabel, Nlabel, Ibuff, Kbuff, Nbuff, Values, Kvals, Nvals, Iplan, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(INOUT) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(INOUT) :: Nord
   INTEGER, INTENT(INOUT) :: Ncurve
   INTEGER, INTENT(INOUT) :: Ihoriz
   CHARACTER(*), INTENT(INOUT) :: C1unit
   CHARACTER(*), INTENT(INOUT) :: C2unit
   CHARACTER(*), INTENT(INOUT) :: C1type
   CHARACTER(*), INTENT(INOUT) :: C2type
   CHARACTER(*), INTENT(INOUT), DIMENSION(*) :: Clabel
   INTEGER, INTENT(INOUT) :: Klabel
   INTEGER, INTENT(INOUT) :: Nlabel
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ibuff
   INTEGER, INTENT(INOUT) :: Kbuff
   INTEGER, INTENT(INOUT) :: Nbuff
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Kvals
   INTEGER, INTENT(INOUT) :: Nvals
   INTEGER, INTENT(INOUT) :: Iplan
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: iuhead
   LOGICAL :: label
   EXTERNAL zspd
   !
   ! End of declarations
   !

   !     SUBROUTINE ZPTPF6 (IFLTAB, CPATH, NPATH, NORD, NCURVE, IHORIZ,
   !    * C1UNIT, C2UNIT, C1TYPE, C2TYPE, CLABEL, KLABEL, NLABEL, IBUFF,
   !    * KBUFF, NBUFF, VALUES, KVALS, NVALS, IPLAN, ISTAT)

   !     Replaced by ZSPD
   !     ------------------------------------------------------------------

   !     INTEGER*6 IFLTAB(*), IBUFF(*), IUHEAD
   !     INTEGER IFLTAB(*), IBUFF(*)

   IF (Nlabel > 0) THEN
      label = .TRUE.
   ELSE
      label = .FALSE.
   END IF

   CALL zspd(Ifltab, Cpath(1:Npath), Nord, Ncurve, Ihoriz, C1unit, C1type, C2unit, C2type, Values, &
         & Clabel, label, iuhead, 0, Iplan, Istat)

END SUBROUTINE zptpfd
