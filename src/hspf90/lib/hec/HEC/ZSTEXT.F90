SUBROUTINE zstext(Ifltab, Cpath, Iunit, Iuhead, Nuhead, Nlines, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdssmz_state
   USE hec_zdssts_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: KLINE = 160
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(1), DIMENSION(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Iunit
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Nuhead
   INTEGER, INTENT(OUT) :: Nlines
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(KLINE) :: cline
   INTEGER(KIND=INT32) :: ichead, nbytes
   INTEGER :: ipos, ist, jtype, maxbyt, nline, npath, nvals
   LOGICAL :: lfound
   EXTERNAL chrhol, chrlnb, zerror, zwritx
   !
   ! End of declarations
   !

   !     Store text data
   !     Reads the data from unit IUNIT

   !     Written by Bill Charley

   !     INTEGER*6 IFLTAB(*), IUHEAD(*), ICHEAD, NBYTES

   !     INTEGER IFLTAB(*), IUHEAD(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   Istat = 0
   maxbyt = KLBUFF * IWord(2)
   CALL chrlnb(Cpath, npath)

   !     If a debug level is on, print out information
   IF (MLevel >= 7) WRITE(MUnit, 99001) Iunit, Nuhead, Cpath(1:npath)
   99001 FORMAT(t5, "----- Enter ZSTEXT  -----", /, t11, "Read from Unit:", i4, &
         &"  User Header Length:", i5, /t11, "Pathname: ", a)

   !     IF (IFLTAB(1).EQ.4) THEN
   !     WRITE (MUNIT, *)'ZSTEXT:  DSS file is not version 6!'
   !     WRITE (MUNIT, *)'Text Data is only applicable to version 6'
   !     ISTAT = -10
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZSTEXT", 0, Ifltab, " ", 0, " ", 0)

   nbytes = 0
   ipos = 0
   Nlines = 0
   DO
      READ(Iunit, 99002, END=100, ERR=300, IOSTAT=ist) cline
      99002 FORMAT(a, a)
      CALL chrlnb(cline, nline)
      IF (nline == 0) nline = 1
      !     IF (CLINE(1:NLINE).EQ.'$EOF') GO TO 200
      !     IF (CLINE(1:NLINE).EQ.CHAR(26)) GO TO 200
      Nlines = Nlines + 1
      !     Count the number of bytes to write (LF + NLINE + CR)
      nbytes = ipos + nline + 2
      IF (nbytes > maxbyt) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99003) Iunit, maxbyt, Cpath(1:npath)
         99003 FORMAT(/, " *****DSS*** ZSTEXT:  ERROR - Insufficient Buffer", &
               &" Space to Store Text Data", /, " Unit:", i5, ",  Maximum Number", "of Bytes:", &
               & i7, /, " Pathname: ", a, /)
         Istat = -3
         GOTO 200
      ELSE
         CALL chrhol(char(10), 1, 1, ilbuff, ipos + 1)
         CALL chrhol(cline, 1, nline, ilbuff, ipos + 2)
         CALL chrhol(char(13), 1, 1, ilbuff, ipos + nline + 2)
         ipos = nbytes
      END IF
   END DO

   100 nvals = ((nbytes - 1) / IWord(2)) + 1
   jtype = 300

   CALL zwritx(Ifltab, Cpath, npath, nbytes, 1, ichead, 0, Iuhead, Nuhead, ilbuff, nvals, jtype, &
         & 0, Istat, lfound)

   200 IF (MLevel >= 7) WRITE(MUnit, 99004) nvals, nbytes, Nlines, Istat
   99004 FORMAT(t5, "----- Exit ZSTEXT, Number of data values ", "stored:", i7, /, t11, &
         &"Number Bytes:", i6, ",  Number Lines:", i5, ",  Status:", i4)

   RETURN

   300 IF (MLevel >= 1) WRITE(MUnit, 99005) Iunit, ist, Cpath(1:npath)
   99005 FORMAT(/, " *****DSS*** ZSTEXT:  ERROR - Unable to Read from", " File.", /, &
         &" Reading from Unit:", i5, ",  Error:", i5, /, " Pathname: ", a, /)
   Istat = -4
   GOTO 200

END SUBROUTINE zstext
