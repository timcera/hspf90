SUBROUTINE dusd3r(R1, Nr1, Icmval, Ncmval, Ibbyte, Istat)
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
   REAL, INTENT(INOUT), DIMENSION(*) :: R1
   INTEGER, INTENT(IN) :: Nr1
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Ncmval) :: Icmval
   INTEGER, INTENT(IN) :: Ibbyte
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ibgelm, ibyte, ireman, istbyt, itmp, nwords
   INTEGER(KIND=INT32) :: i2tmp
   EXTERNAL gethol, puthol, sd32r
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG

   !     INTEGER*6 ICMVAL(NCMVAL), I2TMP

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF 'LDEBUG' IS ACTIVE

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DUSD3R (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA UNCOMPRESSION - SIGNIFICANT DIGITS'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- IF DEBUG OPTION IS TURNED ON, PRINT TRACE SUBROUTINE ARGUMENTS

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'NR1: ', NR1, '  IBBYTE: ', IBBYTE
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- CHECK FOR POSITIVE NR1, IF NOT DISPLAY ERROR AND RETURN

   IF (Nr1 <= 0) THEN
      Istat = -2301
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'NR1 ARRAY ELEMENTS NOT POSITIVE   '
      !           WRITE (MUNIT,*) 'NR1:    ', NR1, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- IF BEGINNING BYTE ( 'IBBYTE' ) IS LESS THAN OR EQUAL TO ZERO,
   ! --- PRINT ERROR MESSAGE AND RETURN.

   IF (Ibbyte <= 0) THEN
      Istat = -2302
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'BEGINNING BYTE IS LESS THAN OR EQUAL TO 0'
      !           WRITE (MUNIT,*) 'IBBYTE: ', IBBYTE, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- SINCE BEGINNING BYTE ('IBBYTE') IS POSITIVE, CALCULATE LOCATION
   ! --- IN 'ICMVAL' ARRAY WHERE COMPRESSION DATA IS TO BE STORED.

   ireman = mod(Ibbyte, NCpw)

   IF (ireman == 0) THEN
      istbyt = NCpw
      ibgelm = Ibbyte / NCpw
   ELSE
      istbyt = ireman
      ibgelm = Ibbyte / NCpw + 1
   END IF

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'IBBYTE:', IBBYTE, ' IREMAN:', IREMAN
   !        WRITE (MUNIT,*) 'IBGELM:', IBGELM, ' ISTBYT:', ISTBYT
   !     ENDIF

   ! --- FIND OUT HOW MANY INTEGER WORDS ARE REQUIRED TO STORE NR1
   ! --- ELEMENTS OF THE R1 ARRAY

   IF (mod(Nr1, NCpw) == 0) THEN
      nwords = Nr1 / NCpw
   ELSE
      nwords = Nr1 / NCpw + 1
   END IF

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'NWORDS:', NWORDS, ' NCPW:', NCPW
   !     ENDIF

   ! --- CHECK TO SEE IF COMPUTED STARTING AND ENDING POSITIONS OF ICMVAL
   ! --- DO NOT EXCEED THE NCMVAL DIMENSION LIMIT

   !     IENELM = IBGELM + NWORDS - 1

   !     IF (IBGELM .GT. NCMVAL .OR. IENELM .GT. NCMVAL) THEN
   !        ISTAT = -2303
   !        IF (LDEBUG) THEN
   !           WRITE (MUNIT,*) 'DIMENSION LIMIT OF NCMVAL EXCEEDED'
   !           WRITE (*,*) 'NCMVAL: ', NCMVAL, ' ISTAT:  ', ISTAT
   !           WRITE (*,*) 'IBGELM: ', IBGELM, ' IENELM: ', IENELM
   !        ENDIF
   !        GOTO 900
   !     ENDIF

   ! --- BUG REPAIR: MUST UNCOMPRESS THE DATA IN REVERSE ORDER TO AVOID
   ! --- OVERWRITING COMPRESSION INFORMATION.

   !     DO 100 I=1,NR1
   DO i = Nr1, 1, -1

      ibyte = istbyt + 2 * i - 2

      ! --- GET FIRST BYTE OF COMPRESSED REAL AND STORE IT

      CALL gethol(Icmval(ibgelm), ibyte, itmp)
      CALL puthol(i2tmp, 1, itmp)

      ! --- GET SECOND BYTE OF COMPRESSED REAL AND STORE IT

      CALL gethol(Icmval(ibgelm), ibyte + 1, itmp)
      CALL puthol(i2tmp, 2, itmp)

      CALL sd32r(i2tmp, R1(i))

   END DO

   ! --- IF LDEBUG ACTIVE, PRINT TRACE OF SUBROUTINE OUTPUT

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DUSD3R - OUTPUT ARRAY R1 - NELMS:', NR1
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R1, NR1 )
   !     ENDIF

   ! --- DONE COMRESSING DATA USING THE THREE SIGNIFICANT DIGITS METHOD.
   ! --- RETURN TO THE CALLING PROGRAM.

END SUBROUTINE dusd3r
