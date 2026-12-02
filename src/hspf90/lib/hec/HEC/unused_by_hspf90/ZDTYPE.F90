SUBROUTINE zdtype(Ifltab, Cpath, Ndata, Lfound, Cdtype, Idtype)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(OUT) :: Ndata
   LOGICAL, INTENT(INOUT) :: Lfound
   CHARACTER(*), INTENT(INOUT) :: Cdtype
   INTEGER, INTENT(OUT) :: Idtype
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER :: intl, ist, istat, n, nhead, npath
   EXTERNAL chrlnb, zcheck, zerror, zgintl, zupath
   !
   ! End of declarations
   !

   !     SUBROUTINE ZDTYP6 (IFLTAB, CPATH, NDATA, LFOUND, CDTYPE, IDTYPE)

   !     Determine the data type of a record and whether it exists

   !     Written by Bill Charley at HEC, 1990.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSKZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZDTYPE", /, t10, "UNIT =", i4, "  PATH: ", a)

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZDTYPE", 0, Ifltab, " ", 0, " ", 0)
   !     IF ((IFLTAB(1).NE.6).AND.(IFLTAB(1).NE.4)) CALL ZERROR (IFLTAB,
   !    * 5, 'ZDTYPE', 0, IFLTAB, ' ', 0, ' ',0)

   !     Check if this record exists

   CALL chrlnb(Cpath, npath)
   CALL zcheck(Ifltab, Cpath, npath, nhead, Ndata, Lfound)

   !     IF ((LFOUND).AND.(IFLTAB(1).EQ.6)) THEN
   IF (Lfound) THEN
      !     Get data type
      Idtype = Ifltab(KDtype)

   ELSE

      Ndata = 0
      Idtype = 0
      !     See if we can determine if this is a time series record
      CALL zupath(Cpath, ibpart, iepart, ilpart, istat)
      IF ((istat == 0) .AND. (ilpart(5) >= 4)) THEN
         ist = 1
         CALL zgintl(intl, Cpath(ibpart(5):iepart(5)), n, ist)
         IF (ist == 0) THEN
            Idtype = 100
         ELSE IF (ist == 1) THEN
            Idtype = 110
         END IF
      END IF

   END IF

   IF (Idtype == 100) THEN
      Cdtype = "RTS"
   ELSE IF (Idtype == 110) THEN
      Cdtype = "ITS"
   ELSE IF (Idtype == 200) THEN
      Cdtype = "PD "
   ELSE IF (Idtype == 300) THEN
      Cdtype = "TXT"
   ELSE
      Cdtype = "UND"
   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99002) Lfound, Idtype, Cdtype
   99002 FORMAT(t6, "-----DSS--Debug: EXIT ZDTYPE;  Found: ", l1, ";  Type:", i4, 2X, a)

END SUBROUTINE zdtype
