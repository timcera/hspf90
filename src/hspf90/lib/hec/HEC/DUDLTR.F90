SUBROUTINE dudltr(R1, Nr1, Iprec, Base, Lbase, Icmval, Ncmval, Ibbyte, Isize, Istat)
   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(8) :: IWds
   INTEGER :: NCmw, NCpw
   COMMON /words / NCmw, NCpw, IWds
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ncmval
   REAL, INTENT(OUT), DIMENSION(*) :: R1
   INTEGER, INTENT(IN) :: Nr1
   INTEGER, INTENT(IN) :: Iprec
   REAL, INTENT(IN) :: Base
   LOGICAL, INTENT(IN) :: Lbase
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Ncmval) :: Icmval
   INTEGER, INTENT(INOUT) :: Ibbyte
   INTEGER, INTENT(IN) :: Isize
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, itmp, j, k1, k2
   INTEGER(KIND=INT32) :: i2tmp, iexp
   REAL :: rexp
   EXTERNAL gethol, puthol
   !
   ! End of declarations
   !

   ! --- SUBROUTINE USED TO COMPRESS REAL DATA USING THE DELTA OR
   ! --- DIFFERENCE METHOD OF DATA COMPRESSION.

   !     LOGICAL LDEBUG

   !     INTEGER*6 ICMVAL(NCMVAL), I2TMP, IEXP

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF 'LDEBUG' IS ACTIVE

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DUDLTR (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA UNCOMPRESSION - THE DELTA SCHEME'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- MAKE SURE THAT SPECIFIED 'ISIZE' IS A REASONABLE VALUE

   IF (Isize <= 0 .OR. Isize >= 7) THEN
      Istat = -2001
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID VALUE SPECIFIED FOR ISIZE !'
      !           WRITE (MUNIT,*) 'VALID RANGE IS: 1 TO 6 BYTES'
      !           WRITE (MUNIT,*) 'ISIZE: ', ISIZE, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- IF DEBUG OPTION IS SET, PRINT TRACE OF INPUT ARGUMENTS

   !     IF (LDEBUG) THEN
   IF (Lbase) THEN
      !           WRITE (MUNIT,*) 'SPECIFIED BASE VALUE:', BASE
      !           WRITE (MUNIT,*) 'COMPUTED BASE VALUE:', BASE
   END IF
   !     ENDIF

   ! --- CHECK NUMBER OF ELEMENTS IN OUTPUT ARRAY - IF TOO FEW,
   ! --- PRINT MESSAGE AND RETURN WITH ISTAT = -1

   IF (Nr1 <= 0) THEN

      Istat = -2002
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'INPUT VALUE NR1 NONPOSITIVE '
      !           WRITE (MUNIT,*) 'UNCOMPRESSION NOT DONE !!   '
      !           WRITE (MUNIT,*) '# VALS: ', NR1, '  ISTAT: ', ISTAT
      !           WRITE (MUNIT,*) ' '
      !        ENDIF
      RETURN

   END IF

   ! --- CHECK FOR RESONABLE PRECISION SPECIFIED BY 'IPREC'. 'IPREC'
   ! --- REPRESENTS THE BASE 10 EXPONENT OF THE PRECISION TO WHICH
   ! --- REAL NUMBERS ARE RESTORED FROM THEIR COMPRESSED FORMS.
   ! --- (2 IS PRECISION TO TENS, AND -2 IS PRECISION TO HUNDRETHS)

   IF (Iprec <= -7 .AND. Iprec >= 7) THEN
      Istat = -2003
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID NUMBER SPECIFIED FOR INPUT '
      !           WRITE (MUNIT,*) 'PRECISION OF THE DELTA SCHEME'
      !           WRITE (MUNIT,*) 'VALID NUMBER OF DIGITS ARE: -6 TO 6'
      !           WRITE (MUNIT,*) 'IPREC: ', IPREC, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- USING IBBYTE (BEGINNING BYTE), CALCULATE LOCATION IN ICMVAL
   ! --- WHERE COMPRESSION DATA LIVES. IF IBBYTE IS LESS THAN OR EQUAL
   ! --- TO ZERO, PRINT ERROR MESSAGE AND RETURN.

   IF (Ibbyte <= 0) THEN
      Istat = -2004
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'BEGINNING BYTE IS LESS THAN OR EQUAL TO 0'
      !           WRITE (MUNIT,*) 'IBBYTE: ', IBBYTE, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   !     IREMAN = MOD(IBBYTE,NCPW)

   !     IF ( IREMAN .EQ. 0 ) THEN
   !        ISTBYT = NCPW
   !        IBGELM = IBBYTE/NCPW
   !     ELSE
   !        ISTBYT = IREMAN
   !        IBGELM = IBBYTE/NCPW + 1
   !     ENDIF

   !     IF (LDEBUG) WRITE (*,*) IBBYTE, IREMAN, IBGELM, ISTBYT

   ! --- LOOP THRU NR1 ELEMENTS IN THE ICMVAL ARRAY, CONVERTING EACH
   ! --- COMPRESSED VALUE BACK TO ITS ORIGINAL VALUE. THE INPUT PRECISION,
   ! --- THE INPUT BASE VALUE, AND THE INPUT COMPRESSION SIZE WILL ALL BE
   ! --- USED TO ACCOMPLISH THIS CONVERSION. NOTE THAT VALUES COMPRESSED
   ! --- BY THIS SCHEME WILL ROUND VALUES TO THE PRECISION SPECIFIED.

   DO i = Nr1, 1, -1

      i2tmp = 0

      DO j = 1, Isize

         !           K1 = NCPW - J + 1
         k1 = j

         k2 = i * Isize + j - Isize

         CALL gethol(Icmval(1), k2, itmp)
         CALL puthol(i2tmp, k1, itmp)

      END DO

      rexp = 10.0**(real(Iprec))
      R1(i) = Base + i2tmp * rexp

      iexp = 8 * Isize
      iexp = 2**iexp - 1
      IF (i2tmp == iexp) R1(i) = -901.0

   END DO

   ! --- IF DEBUG IS ACTIVE, PRINT TRACE OF UNCOMPRESSED OUTPUT ARRAY 'R1'

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DUDLTR - OUTPUT ARRAY R1 - NELMS:', NR1
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R1, NR1 )
   !     ENDIF

END SUBROUTINE dudltr
