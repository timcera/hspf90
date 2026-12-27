SUBROUTINE dcdltr(R1, Nr1, Iprec, Base, Lbase, Icmval, Ncmval, Kcmval, Ibbyte, Isize, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: &
         NCpw
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Kcmval
   REAL, INTENT(IN), DIMENSION(*) :: R1
   INTEGER, INTENT(IN) :: Nr1
   INTEGER, INTENT(IN) :: Iprec
   REAL, INTENT(OUT) :: Base
   LOGICAL, INTENT(INOUT) :: Lbase
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kcmval) :: Icmval
   INTEGER, INTENT(OUT) :: Ncmval
   INTEGER, INTENT(OUT) :: Ibbyte
   INTEGER, INTENT(INOUT) :: Isize
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ibgelm, ienelm, ireman, isav, istbyt, itmp, j, k1, k2, ntotal, nwords
   INTEGER(KIND=INT32) :: i2tmp, idiff
   LOGICAL :: lintlz
   REAL :: rdiff, rexp, rmax, rmin, rsav, rtmp
   EXTERNAL gethol, puthol
   !
   ! End of declarations
   !
   ! --- SUBROUTINE USED TO COMPRESS REAL DATA USING THE DELTA METHOD OF
   ! --- DATA COMPRESSION

   !     LOGICAL LDEBUG, LHEAD

   !     INTEGER*6 ICMVAL(KCMVAL), IDIFF, I2TMP

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF 'LDEBUG' IS ACTIVE

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DCDLTR (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION - THE DELTA SCHEME'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- IF LDEBUG ACTIVE, PRINT TRACE OF SUBROUTINE INPUT

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DCDLTR - INPUT ARRAY R1 - NELMS:', NR1
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R1, NR1 )
   !     ENDIF

   ! --- CHECK INPUT ARRAY FOR TOO MANY (OR TOO FEW) INPUT VALUES

   IF (Nr1 > Kcmval) THEN
      Istat = -1101
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'TOO MANY VALUES TO COMPRESS !!'
      !           WRITE (MUNIT,*)'#VALS: ',NR1,',  ISTAT: ',ISTAT
      !           WRITE (MUNIT,'(1X,''KCMVAL: '',I5)') KCMVAL
      !           WRITE (MUNIT,*) ' '
      !        ENDIF
      RETURN
   END IF

   IF (Nr1 <= 0) THEN
      Istat = -1102
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'TOO FEW VALUES TO COMPRESS !!'
      !           WRITE (MUNIT,*)'#VALS: ',NR1,',  ISTAT: ',ISTAT
      !           WRITE (MUNIT,*) ' '
      !        ENDIF
      RETURN
   END IF

   ! --- CHECK FOR RESONABLE PRECISION SPECIFIED ON INPUT. 'IPREC' SHOULD
   ! --- CONTAIN AN INTEGER REPRESENTATION OF BASE 10 EXPONENT FOR
   ! --- REQUIRED PRECISION (2 IS PRECISION TO TENS, AND -2 IS PRECISION
   ! --- TO HUNDRETHS). IF PRECISION IS REASONABLE, DETERMINE THE SCALING
   ! --- FACTOR 'REXP' BASED ON THE SPECIFIED INPUT PRECISION, 'IPREC'.

   IF (Iprec >= -6 .AND. Iprec <= 6) THEN
      rexp = 10.0**(real(-Iprec))
   ELSE
      Istat = -1103
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID NUMBER OF INPUT SIGNIFICANT DIGITS'
      !           WRITE (MUNIT,*) 'VALID NUMBER OF DIGITS ARE: -6 TO 6'
      !        ENDIF
      RETURN
   END IF

   ! --- CONVERT THE INPUT ARRAY 'R1(I)' TO THE SPECIFIED INPUT PRECISION
   ! --- AND THEN DETERMINE THE MAXIMUM AND MINIMUM VALUES OF THE ARRAY.
   ! --- BYPASS COMPUTATIONS FOR ANY MISSING VALUES THAT ARE FOUND.

   lintlz = .TRUE.

   DO i = 1, Nr1

      IF (R1(i) >= 1.0E+12 .OR. R1(i) <= -1.0E+12) THEN
         Istat = -1108
         !        IF (LDEBUG) THEN
         !           WRITE (MUNIT,*) ' '
         !           WRITE (MUNIT,*) 'DATA ELEMENT EXCEEDS DATA VALUE RANGE:'
         !           WRITE (MUNIT,*) '-1.0 * 10**12 TO +1.0 * 10**12'
         !           WRITE (MUNIT,*) 'DELTA SCHEME - COMPRESSION ABORTED'
         !           WRITE (MUNIT,*) 'ELEMENT # ',I, '  VALUE: ', R1(I)
         !           WRITE (MUNIT,*) ' '
         !        ENDIF
         RETURN
      END IF

      IF (R1(i) == -901.0) CYCLE
      IF (R1(i) == -902.0) CYCLE

      rtmp = anint(R1(i) * rexp) / rexp

      IF (lintlz) THEN
         rmax = rtmp
         rmin = rtmp
         lintlz = .FALSE.
      ELSE
         IF (rtmp > rmax) rmax = rtmp
         IF (rtmp < rmin) rmin = rtmp
      END IF

   END DO

   ! --- IF ARRAY 'R1(I)' CONSISTS ENTIRELY OF MISSING VALUES, THEN
   ! --- SET 'RMAX' AND 'RMIN' TO ZERO

   IF (lintlz) THEN
      rmax = 0.0
      rmin = 0.0
   END IF

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'ARRAY MAX: ', RMAX, '  ARRAY MIN: ', RMIN
   !     ENDIF

   ! --- IF A BASE VALUE IS SPECIFIED ON INPUT, USE IT AS THE MINIMUM
   ! --- OTHERWISE, USE 'RMIN' AS THE BASE VALUE

   IF (Lbase) THEN
      rmin = anint(Base * rexp) / rexp
   ELSE
      Base = rmin
   END IF

   ! --- PRINT OUT BASE VALUE DETERMINED BY COMPUTATION OR INPUT VALUE

   !     IF (LDEBUG) THEN

   !        IF (LBASE) THEN
   !           WRITE (MUNIT,*) 'SPECIFIED BASE: ', BASE
   !        ELSE
   !           WRITE (MUNIT,*) 'COMPUTED BASE: ', BASE
   !        ENDIF

   !     ENDIF

   ! --- TAKE THE DIFFERENCE BETWEEN THE MAXIMUM AND MINIMUM VALUES TO
   ! --- DETERMINE THE NUMBER OF BYTES REQUIRED TO STORE EACH ELEMENT

   rdiff = rmax - rmin
   rtmp = rdiff * rexp

   ! --- IF DIFFERENCE REQUIRES MORE THAN TWO BYTES OF STORAGE (65535),
   ! --- SKIP COMPRESSION AND RETURN WITH STATUS FLAG SET TO -1

   IF (rtmp >= 65535.0) THEN
      Istat = -1104
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'COMPRESSION NOT DONE - DIFFERENCE BETWEEN'
      !           WRITE (MUNIT,*) '   ARRAY MAXIMUM AND MIMIUM TOO GREAT    '
      !        ENDIF
      RETURN
   END IF

   ! --- CONVERT DIFFERENCE BETWEEN MAX AND MIN TO INTEGER DIFFERENCE

   idiff = int(rtmp + 1.0)
   !     IDIFF = INT4( RTMP + 1. )

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'IDIFF: ', IDIFF, ' RDIFF: ', RDIFF
   !        WRITE (MUNIT,*) 'IPREC: ', IPREC, ' REXP:  ', REXP
   !     ENDIF

   IF (idiff <= -1) THEN
      Istat = -1105
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'ERROR IN DETERMINING DIFFERENCE BETWEEN  '
      !           WRITE (MUNIT,*) 'MAXIMUM AND MINIMUM - NO COMPRESSION DONE'
      !        ENDIF
      RETURN
   END IF

   isav = Isize

   IF (idiff >= 0 .AND. idiff <= 254) Isize = 1
   IF (idiff >= 255 .AND. idiff <= 65535) Isize = 2
   !     IF (IDIFF .GE. 65535 .AND. IDIFF .LE. 16777215) ISIZE = 3

   ! --- USE THE SPECIFIED INPUT VALUE FOR 'ISIZE' IF IT EXCEEDS THE
   ! --- COMPUTED VALUE FOR 'ISIZE'.

   !     IF ( ISAV .EQ. 1 .OR. ISAV .EQ. 2 .OR. ISAV .EQ. 3 ) THEN
   IF (isav == 1 .OR. isav == 2) THEN
      IF (isav >= Isize) Isize = isav
   END IF

   ! --- IF 'ISIZE' IS NOT EQUAL TO 1 OR 2, ABORT COMPRESSION !

   IF (Isize/=1 .AND. Isize/=2) THEN
      Istat = -1107
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'ERROR IN DETERMINING NUMBER OF BYTES USED'
      !           WRITE (MUNIT,*) 'TO STORE EACH ELEMENT OF COMPRESSED DATA'
      !           WRITE (MUNIT,*) 'ISIZE: ', ISIZE, '  ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- USING IBBYTE (BEGINNING BYTE), CALCULATE LOCATION IN ICMVAL
   ! --- WHERE COMPRESSION DATA IS SUPPOSED TO LIVE. IF IBBYTE IS
   ! --- LESS THAN OR EQUAL TO ZERO, ASSUME BEGINNING BYTE = 1.

   IF (Ibbyte <= 1) Ibbyte = 1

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
   !        WRITE (MUNIT,*) 'IBBYTE: ', IBBYTE, ' ISIZE:  ', ISIZE
   !        WRITE (MUNIT,*) 'IBGELM: ', IBGELM, ' ISTBYT: ', ISTBYT
   !     ENDIF

   ! --- FIND OUT HOW MANY INTEGER WORDS ARE REQUIRED TO STORE NR1
   ! --- ELEMENTS OF THE R1 ARRAY

   ntotal = Nr1 * Isize

   ireman = mod(ntotal, NCpw)

   IF (ireman == 0) THEN
      nwords = ntotal / NCpw
   ELSE
      nwords = ntotal / NCpw + 1
   END IF

   Ncmval = nwords

   ! --- CHECK TO SEE IF COMPUTED STARTING AND ENDING POSITIONS OF ICMVAL
   ! --- DO NOT EXCEED THE KCMVAL DIMENSION LIMIT

   ienelm = ibgelm + nwords - 1

   IF (ibgelm > Kcmval .OR. ienelm > Kcmval) THEN
      Istat = -1106
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'DIMENSION LIMIT OF KCMVAL EXCEEDED'
      !           WRITE (MUNIT,*) 'KCMVAL: ', KCMVAL, ' ISTAT:  ', ISTAT
      !           WRITE (MUNIT,*) 'IBGELM: ', IBGELM, ' IENELM: ', IENELM
      !           WRITE (MUNIT,*) ' '
      !        ENDIF
      RETURN
   END IF

   ! --- KNOWING THE MINIMUM VALUE AND # BYTES OF PRECISION FOR EACH
   ! --- ELEMENT, COMPUTE THE COMPRESSED VERSION OF EACH REAL ELEMENT
   ! --- AND STORE IN ICMVAL STARTING AT ELEMENT IBBYTE

   DO i = 1, Nr1

      IF ((R1(i)/=-901.0) .AND. (R1(i)/=-902.0)) THEN
         rtmp = anint(R1(i) * rexp) / rexp
         i2tmp = INT(anint((rtmp - rmin) * rexp), KIND=KIND(i2tmp))
      END IF

      rsav = R1(i)

      DO j = 1, Isize

         !           K1 = NCPW - J + 1
         k1 = j

         k2 = i * Isize + j - Isize

         IF ((rsav/=-901.0) .AND. (rsav/=-902.0)) THEN
            CALL gethol(i2tmp, k1, itmp)
            CALL puthol(Icmval(1), k2, itmp)
         ELSE
            !              CALL PUTHOL ( ICMVAL(1), K2, +255 )
            CALL puthol(Icmval(1), k2, -1)
         END IF

      END DO

   END DO

   ! --- IF LDEBUG ACTIVE, PRINT TRACE OF 'ICMVAL' OUTPUT ARRAY

   !     IF (LDEBUG) THEN

   !        LHEAD = .TRUE.

   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DCDLTR - ICMVAL OUTPUT ARRAY - NELMS:', NCMVAL

   !        CALL PRTWRD ( ICMVAL(1), NCMVAL, LHEAD )

   !        WRITE (MUNIT,*) ' '

   !     ENDIF

END SUBROUTINE dcdltr
