SUBROUTINE zstxta(Ifltab, Cpath, Carray, Narray, Iuhead, Nuhead, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdssmz_state
   USE hec_zdssts_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Narray
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   CHARACTER(*), INTENT(INOUT), DIMENSION(Narray) :: Carray
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Nuhead
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ichead, nbytes
   INTEGER :: ipos, jtype, maxbyt, nline, nlines, npath, nvals
   LOGICAL :: lfound
   EXTERNAL chrhol, chrlnb, zerror, zwritx
   !
   ! End of declarations
   !

   !     Store text data passed as array CARRAY.

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IFLTAB(*), IUHEAD(*), ICHEAD, NBYTES

   !     INTEGER IFLTAB(*), IUHEAD(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   Istat = 0
   maxbyt = KLBUFF * IWord(2)
   CALL chrlnb(Cpath, npath)

   !     If a debug level is on, print out information
   IF (MLevel >= 7) WRITE(MUnit, 99001) Narray, Nuhead, Cpath(1:npath)
   99001 FORMAT(t5, "----- Enter ZSTXTA  -----", /, t11, "Number of Lines in Array:", i4, &
         &"  User Header Length:", i5, /t11, "Pathname: ", a)

   !     IF (IFLTAB(1).EQ.4) THEN
   !     WRITE (MUNIT, *)'ZSTXTA:  DSS file is not version 6!'
   !     WRITE (MUNIT, *)'Text Data is only applicable to version 6'
   !     ISTAT = -10
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZXTXTA", 0, Ifltab, " ", 0, " ", 0)

   nbytes = 0
   ipos = 0
   nlines = 0
   DO WHILE (nlines < Narray)
      nlines = nlines + 1
      CALL chrlnb(Carray(nlines), nline)
      IF (nline == 0) nline = 1
      !     Count the number of bytes to write (LF + NLINE + CR)
      nbytes = ipos + nline + 2
      IF (nbytes > maxbyt) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99002) maxbyt, Cpath(1:npath)
         99002 FORMAT(/, " *****DSS*** ZSTXTA:  ERROR - Insufficient Buffer", &
               &" Space to Store Text Data", /",  Maximum Number", "of Bytes:", i7, /, &
               &" Pathname: ", a, /)
         Istat = -3
         GOTO 100
      ELSE
         CALL chrhol(char(10), 1, 1, ilbuff, ipos + 1)
         CALL chrhol(Carray(nlines), 1, nline, ilbuff, ipos + 2)
         CALL chrhol(char(13), 1, 1, ilbuff, ipos + nline + 2)
         ipos = nbytes
      END IF
   END DO

   nvals = ((nbytes - 1) / IWord(2)) + 1
   jtype = 300

   CALL zwritx(Ifltab, Cpath, npath, nbytes, 1, ichead, 0, Iuhead, Nuhead, ilbuff, nvals, jtype, &
         & 0, Istat, lfound)

   100 IF (MLevel >= 7) WRITE(MUnit, 99003) nvals, nbytes, nlines, Istat
   99003 FORMAT(t5, "----- Exit ZSTXTA, Number of data values ", "stored:", i7, /, t11, &
         &"Number Bytes:", i6, ",  Number Lines:", i5, ",  Status:", i4)

   RETURN

END SUBROUTINE zstxta
