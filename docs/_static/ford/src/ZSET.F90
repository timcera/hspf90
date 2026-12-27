!     SUBROUTINE ZSET6 ( CFLG, CSTR, NUMB)

SUBROUTINE zset(Cflg, Cstr, Numb)
   USE hec_zdss_debug_state, ONLY: LDcdbg, &
         MDcunt
   USE hec_zdss_state, ONLY: LFirst
   USE hec_zdsslz_state, ONLY: ldunit, &
         lexcl, &
         lfdate, &
         ltscmp, &
         lszset, &
         lstabl, &
         lprotc, &
         lsqsta, &
         lcatst, &
         lreado, &
         ltol, &
         tol
   USE hec_zdsscz_state, ONLY: ctime, &
         cdate, &
         cprog, &
         csize, &
         cfdate, &
         ctag
   USE hec_zdssiz_state, ONLY: ibver, &
         itype, &
         ihsize, &
         iprec
   USE hec_zdssnz_state, ONLY: iqual, &
         idunit, &
         nsize
   USE hec_zdssmz_state, ONLY: l80col, &
         munit, &
         mlevel
   USE hec_zdsscm_state, ONLY: lmap, &
         ltwcat, &
         lccdat, &
         mapunt
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cflg
   CHARACTER(*), INTENT(IN) :: Cstr
   INTEGER, INTENT(IN) :: Numb
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: cflag, cstrin
   EXTERNAL zinit
   !
   ! End of declarations
   !

   !     SET VARIABLES FOR DSS COMMON BLOCKS

   !     Written by Bill Charley at HEC, 1982.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSCM

   IF (LFirst) THEN
      CALL zinit
      LFirst = .FALSE.
   END IF

   cflag = Cflg
   cstrin = Cstr

   IF (MLevel >= 15) WRITE(MUnit, 99001) cflag, Numb, Cstr
   99001 FORMAT(t2, "-----DSS---Debug:  Enter ZSET;  Flag: ", a, ",  Numb:", i9, ",  String: ", a)

   !     Set Program Name
   IF ((cflag == "PRGN") .OR. (cflag == "PROG")) THEN
      CProg = Cstr

      !     Set trace level (10 and above is an internal trace)
   ELSE IF ((cflag == "MLEV") .OR. (cflag == "MLVL")) THEN
      MLevel = Numb

      !     Set the message unit
   ELSE IF ((cflag == "MUNI") .OR. (cflag == "MLFN")) THEN
      IF ((Numb <= 0) .OR. (Numb >= 200)) GOTO 100
      MUnit = Numb

      !     Set the data's precision
   ELSE IF (cflag == "PREC") THEN
      IF (cstrin(1:3) == "OFF") THEN
         IPrec = 0
      ELSE
         IF ((Numb < 0) .OR. (Numb > 8)) GOTO 100
         IPrec = Numb
      END IF

      !     Set a tolerance for replacing data
   ELSE IF (cflag(1:3) == "TOL") THEN
      IF (cstrin(1:3) == "OFF") THEN
         LTol = .FALSE.
      ELSE
         IF ((Numb < 0) .OR. (Numb > 8)) GOTO 100
         TOl = 0.6 / (10**Numb)
         LTol = .TRUE.
      END IF

      !     Set the unit number to use for the next file to open
   ELSE IF ((cflag == "UNIT") .OR. (cflag == "FILN")) THEN
      IF ((Numb <= 0) .OR. (Numb >= 200)) GOTO 100
      IDunit = Numb
      LDunit = .TRUE.

      !     Turn the catalog map option on
   ELSE IF (cflag == "MAP ") THEN
      IF (cstrin == "ON") THEN
         LMap = .TRUE.
      ELSE
         LMap = .FALSE.
      END IF

      !     Should we exclude missing periods from the condensed catalog?
   ELSE IF (cflag == "CCDA") THEN
      IF (cstrin == "ON") THEN
         LCcdat = .TRUE.
      ELSE
         LCcdat = .FALSE.
      END IF

      !     Set the unit number to write the catalog map to
   ELSE IF (cflag == "MAPU") THEN
      MApunt = Numb

      !     Set the data type
   ELSE IF (cflag == "TYPE") THEN
      IType = Numb

      !     Set the output line length to 80 columns
   ELSE IF (cflag == "80CO") THEN
      IF (cstrin == "ON") THEN
         L80col = .TRUE.
      ELSE
         L80col = .FALSE.
      END IF

      !     Set this file in an exclusive assign mode (Harris only)
   ELSE IF (cflag == "EXCL") THEN
      LExcl = .TRUE.

      !     Set this file in an (exclusive) write lock mode
   ELSE IF (cflag == "WLOC") THEN
      ! ***** TEMP DISABLE OF WRITE LOCK!!! *****
      !   (NEED TO USE CRTN ON AN ABORT)
      !     LWLOCK = .TRUE.
      LExcl = .TRUE.

      !     Set the file creation date (for squeeze only)
   ELSE IF (cflag == "FDAT") THEN
      CFdate = Cstr
      LFdate = .TRUE.

      !     Set the estimated size of the file (e.g., LARGE or 4000)
      !     to use for next call to ZOPEN
   ELSE IF (cflag == "SIZE") THEN
      CSize = " "
      CSize = Cstr
      NSize = Numb
      IHsize = 0
      LSzset = .TRUE.
      IF ((CSize(1:1) == " ") .AND. (NSize < 0)) LSzset = .FALSE.

      !     Set the hash table size code, if squeezing the file
   ELSE IF (cflag == "HSIZ") THEN
      IF ((Numb > 0) .AND. (Numb < 9)) THEN
         IHsize = Numb
         LSzset = .FALSE.
      END IF

      !     Set the file to use a Dynamic or Stable Hash table
   ELSE IF (cflag == "TABL") THEN
      IF (cstrin(1:1) == "S") THEN
         LStabl = .TRUE.
      ELSE
         LStabl = .FALSE.
      END IF

      !     Set the tag for the next record to be written
   ELSE IF (cflag == "TAG ") THEN
      CTag = Cstr

      !     Set the version number for the next record to be written
   ELSE IF (cflag == "RVER") THEN
      IBver = Numb

      !     Set the date for the next record to be written
   ELSE IF (cflag == "RDAT") THEN
      CDate = Cstr

      !     Set the time for the next record to be written
   ELSE IF (cflag == "RTIM") THEN
      CTime = Cstr

      !     Is the quality flag set on?
   ELSE IF ((cflag == "QUAL") .OR. (cflag == "FLAG")) THEN
      IQual = Numb

      !     Set the time window flag for the catalog on or off
   ELSE IF (cflag == "TWCA") THEN
      IF (cstrin == "ON") THEN
         LTwcat = .TRUE.
      ELSE
         LTwcat = .FALSE.
      END IF

      !     Set the Protect mode on (don't write over existing records)
   ELSE IF (cflag == "PROT") THEN
      IF (cstrin == "ON") THEN
         LProtc = .TRUE.
      ELSE
         LProtc = .FALSE.
      END IF

      !     Set the Read Access Only mode on
   ELSE IF (cflag == "READ") THEN
      IF (cstrin == "ON") THEN
         LReado = .TRUE.
      ELSE
         LReado = .FALSE.
      END IF

      !     Compress time-series data when copying records, or
      !     Squeezing the file?
   ELSE IF (cflag == "COMP") THEN
      IF (cstrin == "ON") THEN
         LTscmp = .TRUE.
      ELSE
         LTscmp = .FALSE.
      END IF

      !     Should status be shown when squeezing the file?
   ELSE IF (cflag == "CAST") THEN
      IF (cstrin == "ON") THEN
         LCatst = .TRUE.
      ELSE
         LCatst = .FALSE.
      END IF

      !     Should status be shown when squeezing the file?
   ELSE IF (cflag == "SQST") THEN
      IF (cstrin == "ON") THEN
         LSqsta = .TRUE.
      ELSE
         LSqsta = .FALSE.
      END IF

      !     Should data compression debug be set on?
   ELSE IF (cflag == "DCDB") THEN
      IF (cstrin == "ON") THEN
         LDcdbg = .TRUE.
         IF ((Numb > 0) .AND. (Numb < 100)) MDcunt = Numb
      ELSE
         LDcdbg = .FALSE.
      END IF

   ELSE
      GOTO 100
   END IF

   RETURN

   !     TEMP REMOVAL OF ERROR WRITE FOR USE WITH ZSET4.  BILL CHARLEY
   100 IF (MLevel >= 2) WRITE(MUnit, 99002) cflag, Cstr, Numb
   99002 FORMAT(t5, "-----DSS *** ZSET ERROR: Illegal Flag; ", "Flag: ", a, "  String: ", a, &
         "  Integer:", i8)

END SUBROUTINE zset
