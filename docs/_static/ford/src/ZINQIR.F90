!     SUBROUTINE ZINQI6 ( IFLTAB, CFLG, CALPHA, INUMB)

SUBROUTINE zinqir(Ifltab, Cflg, Calpha, Inumb)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdss_state, ONLY: LFirst
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         knrecs, &
         kfsize, &
         khsize, &
         kdead, &
         kvers, &
         kcreat, &
         kreado, &
         ktable, &
         kiqual, &
         kdtype, &
         kbtag, &
         kiflag, &
         kiver, &
         kiprog, &
         kidate, &
         kitime, &
         kiprec
   USE hec_zdssnz_state, ONLY: nprogc, &
         nversc, &
         ntagc, &
         npflag, &
         ndatec, &
         ntimec
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         jpnbin, &
         nppwrd
   USE hec_zdsscz_state, ONLY: cvers
   USE hec_zdssmz_state, ONLY: l80col, &
         munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(IN) :: Cflg
   CHARACTER(*), INTENT(INOUT) :: Calpha
   INTEGER(KIND=INT32), INTENT(OUT) :: Inumb
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: cflag
   CHARACTER(128) :: ctemp
   REAL :: dead, deads, filsiz
   INTEGER :: idtype, iunit, n
   EXTERNAL chrlnb, getnam, holchr, zinit
   !
   ! End of declarations
   !

   !     Inquire about settings in a DSS file or a record
   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSMZ

   IF (LFirst) THEN
      CALL zinit
      LFirst = .FALSE.
   END IF

   cflag = Cflg

   IF (MLevel >= 15) WRITE(MUnit, 99001) cflag
   99001 FORMAT(t10, "-----DSS---Debug:  Enter ZINQIR;  Flag: -", a, "-")

   !     UNIT: UNIT NUMBER OF DSS FILE
   IF (cflag == "UNIT") THEN
      Inumb = Ifltab(KUnit)

      !     MLEVEL: MESSAGE LEVEL
   ELSE IF ((cflag == "MLEV") .OR. (cflag == "MLVL")) THEN
      Inumb = MLevel

      !     PREC: Data precision of last record read
   ELSE IF (cflag == "PREC") THEN
      IF (INfo(KIflag) == NPflag) THEN
         Inumb = INfo(NPpwrd + KIprec)
         IF ((Inumb < 0) .OR. (Inumb > 8)) Inumb = 0
      ELSE
         Inumb = 0
      END IF

      !     MUNIT: MESSAGE UNIT
   ELSE IF ((cflag == "MUNI") .OR. (cflag == "MLFN")) THEN
      Inumb = MUnit

      !     NAME: NAME OF DSS FILE
   ELSE IF (cflag == "NAME") THEN
      iunit = Ifltab(KUnit)
      CALL getnam(iunit, Calpha, Inumb)
      !     CTEMP = ' '
      !     CALL HOL2CH (IFLTAB(KNAME), CTEMP, 16)
      !     CALL HOL2CH (IFLTAB(KNAME), CTEMP, 8)
      !     CALPHA = CTEMP

      !     RDATE: RECORD DATE
   ELSE IF (cflag == "RDAT") THEN
      ctemp = " "
      CALL holchr(INfo(NPpwrd + KIdate), 1, NDatec, ctemp, 1)
      Calpha = ctemp

      !     RTIME: RECORD TIME
   ELSE IF (cflag == "RTIM") THEN
      ctemp = " "
      CALL holchr(INfo(NPpwrd + KItime), 1, NTimec, ctemp, 1)
      Calpha = ctemp

      !     PROG: PROGRAM
   ELSE IF (cflag == "PROG") THEN
      ctemp = " "
      CALL holchr(INfo(NPpwrd + KIprog), 1, NProgc, ctemp, 1)
      Calpha = ctemp

      !     RVERS: RECORD VERSION
   ELSE IF (cflag == "RVER") THEN
      Inumb = INfo(NPpwrd + KIver)

      !     FLAGS: RECORD DATA FLAGS STORED
   ELSE IF ((cflag == "FLAG") .OR. (cflag == "QUAL")) THEN
      Inumb = INfo(NPpwrd + KIqual)

      !     FDATE: FILE DATE (CREATION DATE)
   ELSE IF (cflag == "FDAT") THEN
      ctemp = " "
      CALL holchr(Ifltab(KCreat), 1, NDatec, ctemp, 1)
      Calpha = ctemp

      !     FVERS: FILE VERSION
   ELSE IF (cflag == "FVER") THEN
      ctemp = " "
      CALL holchr(Ifltab(KVers), 1, NVersc, ctemp, 1)
      Calpha = ctemp

      !     TABLE:  Dynamic or Stable Hash Table
   ELSE IF (cflag == "TABL") THEN
      IF (Ifltab(KTable) == 1) THEN
         Calpha = "DYNAMIC"
      ELSE
         Calpha = "STABLE"
      END IF

   ELSE IF (cflag == "HSIZ") THEN
      Inumb = Ifltab(KHsize)

      !     NREC: NUMBER OF RECORDS
   ELSE IF (cflag == "NREC") THEN
      Inumb = Ifltab(KNrecs)

      !     SIZE: FILE SIZE (IN KBYTES)
   ELSE IF (cflag == "SIZE") THEN
      !     DETERMINE THE NUMBER OF WORDS IN THE FILE
      filsiz = real(Ifltab(KFsize)) - 1.0
      filsiz = filsiz * (512.0 / 508.0)
      !     GET THE NUMBER OF KILOBYTES
      filsiz = (filsiz / 1000.0) * real(IWord(2))
      Inumb = INT(filsiz, KIND=KIND(Inumb))

      !     DEAD: PRECENTAGE DEAD SPACE
   ELSE IF (cflag == "DEAD") THEN
      dead = real(Ifltab(KDead))
      filsiz = real(Ifltab(KFsize)) - 1.0
      deads = (dead / filsiz) * 100.0
      Inumb = INT(deads, KIND=KIND(Inumb))

      !     VERSION: DSS SOFTWARE VERSION
   ELSE IF (cflag == "VERS") THEN
      Calpha = CVers

      !     TYPE:  DATA TYPE (E.G. PARIED DATA)
   ELSE IF (cflag == "TYPE") THEN
      idtype = Ifltab(KDtype)
      Inumb = idtype
      IF (idtype == 100) THEN
         Calpha = "RTS"
      ELSE IF (idtype == 110) THEN
         Calpha = "ITS"
      ELSE IF (idtype == 200) THEN
         Calpha = "PD "
      ELSE IF (idtype == 300) THEN
         Calpha = "TXT"
      ELSE
         Calpha = "UND"
      END IF

      !     80COL:  80 COLUMN OUTPUT ON OR OFF (VS. 132 COL)
   ELSE IF (cflag == "80CO") THEN
      IF (L80col) THEN
         Calpha = "ON"
      ELSE
         Calpha = "OFF"
      END IF

      !     TAG:  TAG OF LAST RECORD ACCESSED
   ELSE IF (cflag(1:3) == "TAG") THEN
      ctemp = " "
      IF ((JPnbin >= 1) .AND. (NPpwrd > 1)) CALL holchr(IPnbin(JPnbin + NPpwrd + KBtag), 1, NTagc, &
            ctemp, 1)
      Calpha = ctemp

      !     Read Only Access
   ELSE IF (cflag == "READ") THEN
      IF (Ifltab(KReado) == 1) THEN
         Calpha = "ON"
      ELSE
         Calpha = "OFF"
      END IF

   ELSE
      IF (MLevel >= 4) WRITE(MUnit, 99002) Cflg
      99002 FORMAT(" ----ZINQIR - Unrecognized Inquire: ", a)
      Inumb = -1
      Calpha = " "
   END IF

   IF (MLevel >= 15) THEN
      CALL chrlnb(Calpha, n)
      IF (n == 0) n = 1
      IF (MLevel >= 15) WRITE(MUnit, 99003) Inumb, Calpha(1:n)
      99003 FORMAT(t10, "-----DSS---Debug:  Exit ZINQIR", /, t10, "Number:", i8, &
            ",  Character: ", &
            a)
   END IF

END SUBROUTINE zinqir
