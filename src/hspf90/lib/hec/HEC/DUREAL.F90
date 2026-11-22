SUBROUTINE dureal(R, Kr, Ibgelm, Nelms, Icmval, Ncmval, Kcmval, Ih, Nh, Istat)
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
   INTEGER, INTENT(INOUT) :: Kr
   INTEGER, INTENT(INOUT) :: Kcmval
   INTEGER, INTENT(INOUT) :: Nh
   REAL, INTENT(INOUT), DIMENSION(Kr) :: R
   INTEGER, INTENT(IN) :: Ibgelm
   INTEGER(KIND=INT32), INTENT(IN) :: Nelms
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kcmval) :: Icmval
   INTEGER, INTENT(OUT) :: Ncmval
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Nh) :: Ih
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   REAL :: base
   INTEGER :: ibase, ibbyte, iprec, isize, iskm, nbits, nbytes, nr1, nr2
   LOGICAL :: lbase, ldelta, lrpeat, lsigdt
   EXTERNAL dhinfo, dudltr, durept, dusd3r, gethol
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG

   !     INTEGER*3 NELMS

   !     INTEGER*6 IH(NH), ICMVAL(KCMVAL)

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   EQUIVALENCE(base, ibase)

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF DEBUG OPTION IS ON

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DUREAL (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA UNCOMPRESSION - REAL NUMBERS'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- IF SPECIFIED BEGINNING ELEMENT IS LESS THAN OR EQUAL TO ZERO,
   ! --- PRINT ERROR MESSAGE AND RETURN TO CALLING PROGRAM.

   IF (Ibgelm <= 0) THEN
      Istat = -2101
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'IBGELM IS LESS THAN OR EQUAL TO ZERO'
      !           WRITE (MUNIT,*) 'IBGELM: ', IBGELM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- CALL SUBROUTINE 'DHINFO' TO GET VALUES FOR 'ISIZE', 'NELMS',
   ! --- 'LRPEAT', 'LDELTA', AND 'LSIGDT'

   CALL dhinfo(Ih, Nh, iskm, nr2, base, lbase, Nelms, isize, iprec, lrpeat, ldelta, lsigdt, Istat)

   !        IF (LDEBUG) THEN
   !           WRITE (MUNIT,*) ' '
   !           WRITE (MUNIT,*) 'ERROR OCCCURED IN SUBROUTINE DHINFO'
   !           WRITE (MUNIT,*) 'ISTAT: ', ISTAT
   !           WRITE (MUNIT,*) ' '
   !        ENDIF
   IF (Istat/=0) RETURN

   ! --- USING ISIZE AND IBGELM, CALCULATE THE STARTING INTEGER WORD
   ! --- WHERE COMPRESSION INFORMATION LIVES.

   ibbyte = Ibgelm * isize - isize + 1

   !     IREMAN = MOD(IBBYTE,NCPW)

   !     IF ( IREMAN .EQ. 0 ) THEN
   !        ISTWRD = IBBYTE/NCPW
   !     ELSE
   !        ISTWRD = IBBYTE/NCPW + 1
   !     ENDIF

   ! --- NOW CALCULATE THE NUMBER OF INTEGER WORDS REQUIRED TO CONTAIN
   ! --- NELMS OF COMPRESSED DATA FOR THE DELTA OR SIGNIFICANT DIGIT
   ! --- SCHEMES

   nbytes = Nelms * isize

   !     IENBYT = IBBYTE + NBYTES - 1

   !     IREMAN = MOD(IENBYT,NCPW)

   !     IF ( IREMAN .EQ. 0 ) THEN
   !        IENWRD = IENBYT/NCPW
   !     ELSE
   !        IENWRD = IENBYT/NCPW + 1
   !     ENDIF

   ! --- NOW UNCOMRESS THE DATA USING THE DELTA SCHEME IF IT IS REQUESTED.
   ! --- THE DELTA OR SIGNIFICANT DIGITS SCHEME MUST BE APPLIED BEFORE
   ! --- THE REPEAT SCHEME IN ORDER CORRECTLY UNPACK THE DATA.

   nr1 = Nelms

   IF (ldelta) THEN

      IF (lrpeat) THEN
         CALL dudltr(real(Icmval), nr2, iprec, base, lbase, Icmval, Ncmval, ibbyte, isize, Istat)
      ELSE
         CALL dudltr(R, nr1, iprec, base, lbase, Icmval, Ncmval, ibbyte, isize, Istat)
      END IF

      !           IF (LDEBUG) THEN
      !              WRITE (MUNIT,*) 'ERROR OCCURRED WHILE UNCOMPRESSING DATA'
      !              WRITE (MUNIT,*) 'USING THE DELTA METHOD'
      !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !           ENDIF
      IF (Istat/=0) RETURN

      IF (.NOT.lrpeat) RETURN

   END IF

   ! --- NEXT, UNCOMPRESS THE DATA USING THE SIGNIFICANT DIGITS METHOD OF
   ! --- DATA COMPRESSION IF THIS SCHEME IS REQUESTED.

   IF (lsigdt) THEN

      IF (lrpeat) THEN
         CALL dusd3r(real(Icmval), nr2, Icmval, Ncmval, ibbyte, Istat)
      ELSE
         CALL dusd3r(R, nr1, Icmval, Ncmval, ibbyte, Istat)
      END IF

      !           IF (LDEBUG) THEN
      !              WRITE (MUNIT,*) 'ERROR OCCURRED WHILE UNCOMPRESSING DATA'
      !              WRITE (MUNIT,*) 'USING THE SIGNIFICANT DIGITS METHOD'
      !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !           ENDIF
      IF (Istat/=0) RETURN

      IF (.NOT.lrpeat) RETURN

   END IF

   ! --- UNCOMPRESS THE DATA USING THE REPEAT COUNT SCHEME, IF REQUESTED

   IF (lrpeat) THEN

      ! --- NEXT, MOVE THE REPEAT COUNT INFORMATION STORED IN THE 'IH' HEADER
      ! --- ARRAY TO THE APPROPRIATE LOCATION IN THE 'ICMVAL' ARRAY.

      CALL gethol(Ih(1), 28, nbytes)
      CALL gethol(Ih(1), 29, nbits)
      !       WRITE (*,*) 'NBYTES: ', NBYTES, ' NBITS: ', NBITS

      nbytes = nbytes - 4

      !       NR = 8*NBYTES - ((NCPW*8)-NBITS)

      IF (mod(nbytes, NCpw) == 0) THEN
         Ncmval = nbytes / NCpw
      ELSE
         Ncmval = nbytes / NCpw + 1
      END IF

      ! --- NEXT, UNCOMPRESS THE DATA USING THE REPEAT SCHEME.

      !        CALL DUREPT ( R, NR1, ICMVAL(1), NR2, IH(11), NH, ISTAT )
      !        CALL DUREPT ( R, NR1, ICMVAL(1), NR2, IH(6), NH, ISTAT )
      CALL durept(R, nr1, Icmval(1), nr2, Ih(9), Nh, Istat)

      !           IF (LDEBUG) THEN
      !              WRITE (MUNIT,*) 'SUBROUTINE DUREAL:'
      !              WRITE (MUNIT,*) 'ERROR OCCURRED WHILE UNCOMPRESSING DATA'
      !              WRITE (MUNIT,*) 'USING THE REPEAT METHOD SCHEME.'
      !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !           ENDIF
      IF (Istat/=0) THEN
      END IF

   END IF

   ! --- RETURN TO CALLING PROGRAM WITH UNCOMPRESSED DATA OR WITH ERROR
   ! --- MESSAGES DESCRIBING ANY PROBLEMS

END SUBROUTINE dureal
