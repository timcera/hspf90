SUBROUTINE zrtext(Ifltab, Cpath, Iunit, Iuhead, Kuhead, Nuhead, Lccntl, Nlines, Istat)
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
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Iunit
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Kuhead
   INTEGER, INTENT(INOUT) :: Nuhead
   LOGICAL, INTENT(INOUT) :: Lccntl
   INTEGER, INTENT(OUT) :: Nlines
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(KLINE) :: cline, cline2
   INTEGER :: i, ipos, jpos, jst, kpos, n, nbuff, npath, npos
   INTEGER(KIND=INT32) :: ichead, jtype, nbytes
   LOGICAL :: lfound
   EXTERNAL chrlnb, holchr, zerror, zinqir, zreadx
   !
   ! End of declarations
   !

   !     Retrieve Text data, writing the text to unit IUNIT
   !     If LCCNTL is true, place a space before each line
   !     to act as carriage control
   !     NLINES is returned with the number of lines retrieved

   !     Written by Bill Charley at HEC, 1990

   !     INTEGER*6 IFLTAB(*), IUHEAD(*), ICHEAD, NBYTES
   !     INTEGER IFLTAB(*), IUHEAD(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   !     IF (IFLTAB(1).EQ.4) THEN
   !     WRITE (MUNIT, *)'ZRTEXT:  DSS file is not version 6!'
   !     WRITE (MUNIT, *)'Text Data is only applicable to version 6'
   !     ISTAT = -10
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRTEXT", 0, Ifltab, " ", 0, " ", 0)

   Istat = 0
   CALL chrlnb(Cpath, npath)

   !     If a debug level is on, print out information
   IF (MLevel >= 7) WRITE(MUnit, 99001) Iunit, Kuhead, Lccntl, Cpath(1:npath)
   99001 FORMAT(t5, "----- Enter ZRTEXT  -----", /, t11, "Write to Unit:", i4, &
         &"  User Header Dimension:", i5, ",  Carriage Control:", l2, /, t11, "Pathname: ", a)

   CALL zreadx(Ifltab, Cpath, nbytes, 1, n, ichead, 0, n, Iuhead, Kuhead, Nuhead, ilbuff, KLBUFF, &
         & nbuff, 0, lfound)

   IF (.NOT.lfound) THEN
      Istat = -1
      GOTO 100
   END IF

   CALL zinqir(Ifltab, "TYPE", cline, jtype)
   IF (jtype/=300) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99002) jtype, Cpath(1:npath)
      99002 FORMAT(/, " *****DSS*** ZRTEXT:  ERROR - Record Not Identified", " as TEXT data.", /, &
            &" Data Type:", i5, /, " Pathname: ", a)
      Istat = -2

      !     Some day replace this with ZRDBUF!!!!
   ELSE IF (nbuff > KLBUFF) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99003) Iunit, nbuff, KLBUFF, Cpath(1:npath)
      99003 FORMAT(/, " *****DSS*** ZRTEXT:  ERROR - Insufficient Buffer", " Space to Read" // &
            " Text Data", &
            & /, " Unit:", i5, ",  Buffer Required", i7, "  Buffer Supplied:", i7, /, &
            &" Pathname: ", a, /)
      Istat = -3
   ELSE

      n = nbuff * IWord(2)
      !     IF (NBYTES.GT.N) THEN ???

      jpos = 1
      ipos = 0
      npos = 0
      Nlines = 0
      !     If the first character is a line feed, ignore it
      CALL holchr(ilbuff, 1, 1, cline, 1)
      IF (cline(1:1) == char(10)) jpos = 2
      Loop_1_1: DO

         n = nbytes - ipos
         IF (n <= 0) EXIT Loop_1_1
         IF (n > KLINE) n = KLINE
         CALL holchr(ilbuff, ipos + 1, n, cline, 1)
         ipos = ipos + n
         Loop_2_2: DO

            !     Look for a carriage return
            i = index(cline(jpos:n), char(13))

            IF (i == 0) THEN
               cline2 = cline(jpos:)
               npos = KLINE - jpos + 1
               jpos = 1
               EXIT Loop_2_2
            ELSE
               kpos = jpos + i - 2
            END IF

            Nlines = Nlines + 1
            IF (npos/=0) THEN
               IF (kpos < jpos) THEN
                  IF (Lccntl) THEN
                     WRITE(Iunit, 99004, ERR=200, IOSTAT=jst) cline2(1:npos)
                  ELSE
                     WRITE(Iunit, 99005, ERR=200, IOSTAT=jst) cline2(1:npos)
                  END IF
               ELSE IF (Lccntl) THEN
                  WRITE(Iunit, 99004, ERR=200, IOSTAT=jst) cline2(1:npos), cline(jpos:kpos)
               ELSE
                  WRITE(Iunit, 99005, ERR=200, IOSTAT=jst) cline2(1:npos), cline(jpos:kpos)
               END IF
               npos = 0
            ELSE IF (kpos < jpos) THEN
               !     Write out a blank line
               WRITE(Iunit, *) " "
            ELSE IF (Lccntl) THEN
               WRITE(Iunit, 99004, ERR=200, IOSTAT=jst) cline(jpos:kpos)
            ELSE
               WRITE(Iunit, 99005, ERR=200, IOSTAT=jst) cline(jpos:kpos)

            END IF

            jpos = kpos + 3
            IF (jpos > KLINE) THEN
               jpos = jpos - KLINE
               EXIT Loop_2_2
            ELSE IF (jpos > n) THEN
               EXIT Loop_1_1
            END IF
         END DO Loop_2_2
      END DO Loop_1_1
   END IF

   100 IF (MLevel >= 7) WRITE(MUnit, 99006) nbuff, nbytes, Nlines, Istat
   99006 FORMAT(t5, "----- Exit ZRTEXT, Number of data values read:", i5, /, t11, &
         "Number Bytes:", &
         & i6, ",  Number Lines:", i5, ",  Status:", i5)

   RETURN

   200 IF (MLevel >= 1) WRITE(MUnit, 99007) Iunit, jst, Cpath(1:npath)
   99007 FORMAT(/, " *****DSS*** ZRTEXT:  ERROR During Write", /, " Writing to Unit:", i5, &
         &",  Error:", i5, /, " Pathname: ", a, /)
   Istat = -4
   GOTO 100
   99004 FORMAT(1X, a, a)
   99005 FORMAT(a, a)

END SUBROUTINE zrtext
