SUBROUTINE dhinfo(Ih, Nh, Iskm, Nr2, Base, Lbase, Nelms, Isize, Iprec, Lrpeat, Ldelta, Lsigdt, &
      & Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ih
   INTEGER, INTENT(INOUT) :: Nh
   INTEGER, INTENT(OUT) :: Iskm
   INTEGER, INTENT(OUT) :: Nr2
   REAL, INTENT(OUT) :: Base
   LOGICAL, INTENT(OUT) :: Lbase
   INTEGER(KIND=INT32), INTENT(IN) :: Nelms
   INTEGER, INTENT(INOUT) :: Isize
   INTEGER, INTENT(OUT) :: Iprec
   LOGICAL, INTENT(OUT) :: Lrpeat
   LOGICAL, INTENT(OUT) :: Ldelta
   LOGICAL, INTENT(OUT) :: Lsigdt
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ibit, ibyte, itmp, ivers, jskm, lb, nbits, nbytes, ntmp
   INTEGER(KIND=INT32) :: ibase
   INTEGER, DIMENSION(6) :: istbyt
   REAL :: rbase
   EXTERNAL bits, dhchek, gethol, puthol
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG

   !     INTEGER*3 NELMS

   !     INTEGER*6 IH(*), IBASE

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   EQUIVALENCE(rbase, ibase)

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF DEBUG OPTION IS ON

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DHINFO (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION HEADER - INFORMATION'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- INITIALIZE VARIABLES USED IN SUBROUTINE

   Iskm = 0
   Iprec = 0

   Base = 0.0
   Lbase = .FALSE.

   ! --- BEFORE RETRIEVING INFORMATION FROM THE DATA COMPRESSION HEADER,
   ! --- CALL 'DHCHEK' TO CHECK THE INTEGRITY OF THE DATA COMPRESSION
   ! --  HEADER. IF 'ISTAT' IS NOT EQUAL TO ZERO, PRINT ERROR MESSAGE.

   CALL dhchek(istbyt, Ih, Nh, Istat)

   !        IF (LDEBUG) THEN
   !           WRITE (MUNIT,*) ' '
   !           WRITE (MUNIT,*) 'ERROR OCCCURED IN SUBROUTINE DHCHEK'
   !           WRITE (MUNIT,*) 'DATA COMPRESSION HEADER PROBABLY CORRUPT'
   !           WRITE (MUNIT,*) 'ISTAT: ', ISTAT, ' NH: ', NH
   !           WRITE (MUNIT,*) ' '
   !        ENDIF
   IF (Istat/=0) RETURN

   ! --- DETERMINE WHICH COMPRESSION SCHEMES ARE USED. IF SCHEME NUMBER HAS
   ! --- BEEN CORRUPTED AND IS NOT VALID, PRINT ERROR MESSAGE AND RETURN.

   Lrpeat = .FALSE.
   Ldelta = .FALSE.
   Lsigdt = .FALSE.

   CALL gethol(Ih(1), 4, Iskm)

   IF (Iskm <= 0 .OR. Iskm >= 6) THEN
      Istat = -1701
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID DATA COMPRESSION SCHEME NUMBER'
      !           WRITE (MUNIT,*) 'ISKM:  ', ISKM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   jskm = Iskm

   DO i = 7, 0, -1

      IF (jskm >= 2**i) THEN
         IF (i == 0) Lrpeat = .TRUE.
         IF (i == 1) Ldelta = .TRUE.
         IF (i == 2) Lsigdt = .TRUE.
         jskm = jskm - 2**i
      END IF

   END DO

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) 'LRPEAT: ', LRPEAT
   !        WRITE (MUNIT,*) 'LDELTA: ', LDELTA
   !        WRITE (MUNIT,*) 'LSIGDT: ', LSIGDT
   !     ENDIF

   ! --- COMPRESSION SCHEME NUMBER IS VALID. DOUBLE CHECK THAT BOTH THE
   ! --- DELTA AND SIGNIFICANT DIGITS METHODS HAVE NOT BEEN CALLED
   ! --- SIMULTANEOUSLY.

   IF (Ldelta .AND. Lsigdt) THEN
      Istat = -1702
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'ERROR - THE DELTA AND SIGNIFICANT DIGITS'
      !           WRITE (MUNIT,*) 'SCHEMES HAVE BOTH BEEN REQUESTED'
      !           WRITE (MUNIT,*) 'ISKM: ', ISKM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- GET 'NELMS' FROM THE HEADER ARRAY

   CALL gethol(Ih, 5, ntmp)
   CALL puthol(Nelms, 1, ntmp)
   CALL gethol(Ih, 6, ntmp)
   CALL puthol(Nelms, 2, ntmp)
   CALL gethol(Ih, 7, ntmp)
   CALL puthol(Nelms, 3, ntmp)

   CALL gethol(Ih, 8, ntmp)
   CALL puthol(Nelms, 4, ntmp)

   !        IF ( LDEBUG ) THEN
   !           WRITE (MUNIT,*) ' '
   !           WRITE (MUNIT,*) '# ARRAY ELEMENTS: ', NELMS
   !        ENDIF

   IF (Nelms <= 0) THEN
      Istat = -1703
      !        WRITE (MUNIT,*) 'ERROR: NELMS IS LESS THAN 1'
      !        WRITE (MUNIT,*) 'NELMS: ', NELMS, ' ISTAT: ', ISTAT
      RETURN
   END IF

   ! --- IF THE REPEAT SCHEME IS REQUESTED, DETERMINE THE NUMBER OF
   ! --- NON-REPEATED REALS THAT HAVE BEEN COMPRESSED, BY COUNTING
   ! --- THE NUMBER OF COMPRESSION BITS THAT ARE SET IN THE 'IH' ARRAY

   Nr2 = 0

   IF (Lrpeat) THEN

      DO i = 1, Nelms
         !           CALL BITS (IH(6), I, IBIT, .TRUE.)
         CALL bits(Ih(9), i, ibit, .TRUE.)
         IF (ibit == 0) Nr2 = Nr2 + 1
      END DO

      !         IF ( LDEBUG ) WRITE (MUNIT,*) 'NR2: ', NR2

   END IF

   ! --- IF THE DELTA SCHEME WAS USED FOR DATA COMPRESSION, DETERMINE
   ! --- 'ISIZE', 'IPREC', 'LBASE', AND 'BASE'.

   IF (Ldelta) THEN

      CALL gethol(Ih, 9, itmp)
      IF (char(itmp) == "D") THEN
         CALL gethol(Ih, 10, ivers)
         CALL gethol(Ih, 11, nbytes)
         !           CALL GETHOL ( IH, ISTBYT(2)+3, ISIZE )
         CALL gethol(Ih, 12, Isize)
         CALL gethol(Ih, 13, Iprec)
      ELSE
         !           WRITE (MUNIT,*) 'PROBLEM IN DHINFO'
         Istat = -1704
         RETURN
      END IF

      ! --- REMOVE BIAS FROM IPREC TO GET NEGATIVE 'IPREC'

      Iprec = Iprec - 10

      CALL gethol(Ih, 14, lb)

      IF (lb/=0) THEN
         Lbase = .TRUE.
      ELSE
         Lbase = .FALSE.
      END IF

      !        DO 300 I=1,6
      DO i = 1, 4
         CALL gethol(Ih(1), i + 15, ibyte)
         CALL puthol(ibase, i, ibyte)
      END DO

      Base = rbase

      !        IF ( LDEBUG ) THEN

      !           WRITE (MUNIT,*) 'IPREC: ', IPREC, ' ISIZE: ', ISIZE

      !           IF ( LBASE ) THEN
      !              WRITE (MUNIT,*) 'SPECIFIED BASE VALUE: ', BASE
      !           ELSE
      !              WRITE (MUNIT,*) 'COMPUTED BASE VALUE: ', BASE
      !           ENDIF

      !        ENDIF

   END IF

   ! --- IF THE SIGNIFICANT DIGITS METHOD OF DATA COMPRESSION WAS USED,
   ! --- DETERMINE THE NUMBER OF BYTES USED TO COMRESS EACH DATA ITEM.

   IF (Lsigdt) THEN

      !        CALL GETHOL ( IH, ISTBYT(3)+3, ISIZE )
      CALL gethol(Ih, 25, Isize)

      IF (Lrpeat) THEN
      END IF

   END IF

   ! --- IF THE REPEAT COUNT SCHEME OF DATA COMPRESSION IS USED,
   ! --- GET 'NBYTES' AND 'NBITS' FROM THE HEADER.

   IF (Lrpeat) THEN

      CALL gethol(Ih(1), 28, nbytes)
      CALL gethol(Ih(1), 29, nbits)

   END IF

   ! --- RETURN TO CALLING PROGRAM WITH UNCOMPRESSED DATA OR WITH ERROR
   ! --- MESSAGES DESCRIBING ANY PROBLEMS

END SUBROUTINE dhinfo
