SUBROUTINE dcsd3r(R1, Nr1, Icmval, Ncmval, Kcmval, Ibbyte, Istat)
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
   INTEGER, INTENT(IN) :: Kcmval
   REAL, INTENT(INOUT), DIMENSION(*) :: R1
   INTEGER, INTENT(IN) :: Nr1
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kcmval) :: Icmval
   INTEGER, INTENT(OUT) :: Ncmval
   INTEGER, INTENT(IN) :: Ibbyte
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ibgelm, ibyte, ienelm, ireman, istbyt, itmp, ntotal, nwords
   INTEGER(KIND=INT32) :: i2tmp
   EXTERNAL gethol, puthol, r2sd3
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG

   !     INTEGER*6 ICMVAL(KCMVAL), I2TMP

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF 'LDEBUG' IS ACTIVE

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DCSD3R (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION - SIGNIFICANT DIGITS'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- IF 'NR1' IS NEGATIVE OR ZERO, DISPLAY ERROR MESSAGE AND RETURN.

   IF (Nr1 <= 0) THEN
      Istat = -1501
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'NR1 ARRAY ELEMENTS NOT POSITIVE   '
      !           WRITE (MUNIT,*) 'NR1:    ', NR1, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- IF LDEBUG ACTIVE, PRINT TRACE OF SUBROUTINE INPUT

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DCSD3R - INPUT ARRAY R1 - NELMS:', NR1
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R1, NR1 )
   !     ENDIF

   ! --- IF BEGINNING BYTE ( 'IBBYTE' ) IS LESS THAN OR EQUAL TO ZERO,
   ! --- PRINT ERROR MESSAGE AND RETURN.

   IF (Ibbyte <= 0) THEN
      Istat = -1502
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
   ! --- ELEMENTS OF THE R1 ARRAY USING 2 BYTES FOR EACH ELEMENT

   ntotal = Nr1 * 2

   IF (mod(ntotal, NCpw) == 0) THEN
      nwords = ntotal / NCpw
   ELSE
      nwords = ntotal / NCpw + 1
   END IF

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'NWORDS:', NWORDS, ' NCPW:', NCPW
   !     ENDIF

   ! --- CHECK TO SEE IF COMPUTED STARTING AND ENDING POSITIONS OF ICMVAL
   ! --- DO NOT EXCEED THE KCMVAL DIMENSION LIMIT

   ienelm = ibgelm + nwords - 1
   Ncmval = ienelm

   IF (ibgelm > Kcmval .OR. ienelm > Kcmval) THEN
      Istat = -1503
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'DIMENSION LIMIT OF KCMVAL EXCEEDED'
      !           WRITE (MUNIT,*) 'KCMVAL: ', KCMVAL, ' ISTAT:  ', ISTAT
      !           WRITE (MUNIT,*) 'IBGELM: ', IBGELM, ' IENELM: ', IENELM
      !        ENDIF
      RETURN
   END IF

   ! --- CONVERT EACH REAL ARRAY ELEMENT OF ARRAY 'R1' INTO A 2-BYTE
   ! --- VALUE USING THE THREE SIGNIFICANT DIGITS METHOD OF COMPRESSION.
   ! --- PLACE PAIRS OF COMPRESSION BYTES INTO THE 'ICMVAL' ARRAY
   ! --- STARTING AT 'IBBYTE' (REPRESENTED BY 'IBGELM' AND 'ISTBYT').

   DO i = 1, Nr1

      ! --- DETERMINE LOCATION IN 'ICMVAL' WHERE COMPRESSION BYTES
      ! --- ARE TO BE STORED.

      ibyte = istbyt + 2 * i - 2

      ! --- GET 2-BYTE COMPRESSED REPRESENTATION OF REAL ARRAY ELEMENT 'R1(I)'

      CALL r2sd3(R1(i), i2tmp)

      ! --- GET FIRST BYTE OF COMPRESSED REAL AND STORE IT IN 'ICMVAL'.

      CALL gethol(i2tmp, 1, itmp)
      CALL puthol(Icmval(ibgelm), ibyte, itmp)

      ! --- GET SECOND BYTE OF COMPRESSED REAL AND STORE IT IN 'ICMVAL'.

      CALL gethol(i2tmp, 2, itmp)
      CALL puthol(Icmval(ibgelm), ibyte + 1, itmp)

   END DO

   ! --- DONE COMPRESSING DATA USING THE THREE SIGNIFICANT DIGITS METHOD.

END SUBROUTINE dcsd3r
