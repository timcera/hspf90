SUBROUTINE dcreal(R, Nr, Iskm, Base, Lbase, Isize, Iprec, Icmval, Ncmval, Kcmval, Ih, Nh, Kh, &
      & Istat)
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
   INTEGER, INTENT(INOUT) :: Kh
   REAL, INTENT(INOUT), DIMENSION(*) :: R
   INTEGER, INTENT(IN) :: Nr
   INTEGER, INTENT(IN) :: Iskm
   REAL, INTENT(IN) :: Base
   LOGICAL, INTENT(INOUT) :: Lbase
   INTEGER, INTENT(INOUT) :: Isize
   INTEGER, INTENT(INOUT) :: Iprec
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kcmval) :: Icmval
   INTEGER, INTENT(OUT) :: Ncmval
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kh) :: Ih
   INTEGER, INTENT(INOUT) :: Nh
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ibbyte, ibyte, ibytes, iend, jskm, nbase, nbits, nbytes, nr2, nwords
   INTEGER(KIND=INT32) :: ibase, nelms
   LOGICAL :: ldelta, lrpeat, lsigdt
   REAL :: rbase
   EXTERNAL dcdltr, dcrept, dcsd3r, dhinit, gethol, puthol
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG

   !     INTEGER*3 NELMS

   !     INTEGER*6 IH(KH), ICMVAL(KCMVAL), IBASE

   EQUIVALENCE(rbase, ibase)

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF DEBUG OPTION IS ON

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DCREAL (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION - REAL NUMBERS'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- CHECK TO SEE IF NUMBER OF INPUT ELEMENTS IS LESS THAN OR EQUAL TO
   ! --- ZERO. IF SO, PRINT ERROR MESSAGE AND RETURN.

   IF (Nr <= 0) THEN
      Istat = -1301
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'NUMBER OF INPUT ELEMENTS LESS THAN 1 '
      !           WRITE (MUNIT,*) 'NR: ', NR, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- DOUBLE CHECK THAT KCMVAL, THE DIMENSIONAL LIMIT OF ICMVAL, IS
   ! --- POSITIVE. IF NOT, PRINT ERROR MESSAGE AND RETURN.

   IF (Kcmval <= 0) THEN
      Istat = -1302
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'KCMVAL NOT POSITIVE  '
      !           WRITE (MUNIT,*) 'KCMVAL:  ', KCMVAL, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- CHECK TO SEE IF VALID SCHEME IS REQUESTED. IF SCHEME NUMBER IS
   ! --- NOT VALID, PRINT ERROR MESSAGE AND RETURN TO CALLING PROGRAM.

   IF (Iskm <= 0 .OR. Iskm >= 6) THEN
      Istat = -1303
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID SCHEME NUMBER'
      !           WRITE (MUNIT,*) 'ISKM:    ', ISKM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- SAVE SCHEME NUMBER BEFORE DETERMINING WHICH SCHEMES ARE USED.

   jskm = Iskm

   ! --- SCHEME NUMBER IS VALID, SO DETERMINE WHICH COMPRESSION SCHEMES
   ! --- ARE REQUESTED BY SETTING RESPECTIVE LOGICAL VARIABLES.

   lrpeat = .FALSE.
   ldelta = .FALSE.
   lsigdt = .FALSE.

   DO i = 7, 0, -1

      IF (jskm >= 2**i) THEN
         IF (i == 0) lrpeat = .TRUE.
         IF (i == 1) ldelta = .TRUE.
         IF (i == 2) lsigdt = .TRUE.
         jskm = jskm - 2**i
      END IF

   END DO

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) 'LRPEAT: ', LRPEAT
   !        WRITE (MUNIT,*) 'LDELTA: ', LDELTA
   !        WRITE (MUNIT,*) 'LSIGDT: ', LSIGDT
   !     ENDIF

   ! --- IF BOTH THE DELTA AND SIGNIFICANT DIGITS SCHEMES HAVE BEEN
   ! --- REQUESTED, PRINT ERROR MESSAGE AND RETURN. THESE SCHEMES ARE
   ! --- MUTUALLY EXCLUSIVE.

   IF ((ldelta) .AND. (lsigdt)) THEN
      Istat = -1304
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'DELTA AND SIGNIFICANT DIGITS SCHEMES'
      !           WRITE (MUNIT,*) 'HAVE BOTH BEEN REQUESTED - METHODS'
      !           WRITE (MUNIT,*) 'ARE MUTUALLY EXCLUSIVE.'
      !           WRITE (MUNIT,*) 'ISKM:    ', ISKM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- SINCE A VALID COMPRESSION SCHEME OR SCHEME COMBINATION HAS BEEN
   ! --- REQUESTED, INITIALIZE THE COMPRESSION HEADER ARRAY BEFORE
   ! --- STARTING THE ACTUAL DATA COMPRESSION.

   nelms = Nr

   CALL dhinit(Base, ibase, nbase, Ih, Nh, Iprec, Isize, Iskm, nbits, nbytes, nelms, Istat, Lbase,&
         & ldelta, lsigdt)

   ! --- NOW START DATA COMPRESSION. IF THE REPEAT METHOD IS REQUESTED,
   ! --- COMPRESS THE DATA USING THIS METHOD.

   IF (lrpeat) THEN

      !        CALL DCREPT ( R, NR, ICMVAL(1), NR2, IH(11), NH, KH, ISTAT)
      !        CALL DCREPT ( R, NR, ICMVAL(1), NR2, IH(6), NH, KH, ISTAT)
      CALL dcrept(R, Nr, Icmval(1), nr2, Ih(9), Nh, Kh, Istat)

      ! --- CHECK TO SEE IF REPEAT COUNT PROCESSED CORRECTLY (ISTAT = 0).
      ! --- IF NOT, PRINT ERROR MESSAGE AND RETURN.

      !           IF (LDEBUG) THEN
      !              WRITE (MUNIT,*) 'ERROR OCCURRED WHILE COMPRESSING DATA'
      !              WRITE (MUNIT,*) 'USING THE REPEAT DATA METHOD'
      !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !           ENDIF
      IF (Istat/=0) RETURN

      ! --- SINCE REPEAT COUNT PROCESSED CORRECTLY, UPDATE THE BYTE COUNT
      ! --- IN THE 'IH' HEADER ARRAY.

      ibytes = NCpw * Nh

      CALL gethol(Ih(1), 28, nbytes)
      nbytes = ibytes + nbytes + 1
      CALL puthol(Ih(1), 28, nbytes)

      iend = ibytes + 33 + 1
      CALL puthol(Ih(1), iend, ichar("E"))

      ! --- COMPUTE THE NUMBER OF BYTES REQUIRED TO STORE ALL OF THE
      ! --- COMPRESSION BITS AND THE NUMBER OF BITS THAT WILL BE ACTIVE
      ! --- IN THE LAST BYTE.

      nbits = mod(Nr, NCpw * 8)
      CALL puthol(Ih(1), 29, nbits)

      IF (nbits == 0) THEN
         nwords = Nr / (NCpw * 8)
      ELSE
         nwords = Nr / (NCpw * 8) + 1
      END IF

      nbytes = nwords * NCpw

      ! --- PLACE NUMBER OF INTEGER WORDS FOR THE 'IH' ARRAY INTO 'NH'.
      ! --- THIS VALUE SHOULD INCLUDE THE COMPRESSION BIT INFO.

      !        NH = NWORDS + 11
      !        NH = NWORDS + 6
      Nh = nwords + 9

      IF (nbytes/=ibytes) THEN
         Istat = -1305
         !           IF (LDEBUG) THEN
         !              WRITE (MUNIT,*) 'COMPUTED NUMBER OF COMPRESSED INTEGER'
         !              WRITE (MUNIT,*) 'WORDS DOES NOT AGREE WITH ACTUAL NUMBER'
         !              WRITE (MUNIT,*) 'NBYTES: ', NBYTES, ' NBYTES: ', NBYTES
         !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
         !           ENDIF
         RETURN
      END IF

      ! --- IF THE REPEAT COUNT SCHEME IS REQUESTED BY ITSELF, DETERMINE THE
      ! --- THE NUMBER OF ELEMENTS IN THE 'ICMVAL' ARRAY AND RETURN TO THE
      ! --- CALLING PROGRAM.

      IF (.NOT.ldelta .AND. .NOT.lsigdt) THEN

         Ncmval = nr2

         RETURN

      END IF

   END IF

   ! --- DELTA SCHEME COMPRESSION BEGINS HERE. BE SURE TO CHECK IF THE
   ! --- DATA WAS PREVIOUSLY COMPRESSED BY THE REPEAT METHOD. IF THE
   ! --- REPEAT SCHEME WAS USED, COMPRESS THE 'ICMVAL' ARRAY OUTPUT FROM
   ! --- THE REPEAT SCHEME, OTHERWISE COMPRESS THE INPUT ARRAY 'R'.

   IF (ldelta) THEN

      ibbyte = 1

      IF (lrpeat) THEN
         CALL dcdltr(real(Icmval), nr2, Iprec, Base, Lbase, Icmval, Ncmval, Kcmval, ibbyte, Isize,&
               & Istat)
      ELSE
         CALL dcdltr(R, Nr, Iprec, Base, Lbase, Icmval, Ncmval, Kcmval, ibbyte, Isize, Istat)
      END IF

      !           IF (LDEBUG) THEN
      !              WRITE (MUNIT,*) 'ERROR OCCURRED WHILE COMPRESSING DATA'
      !              WRITE (MUNIT,*) 'USING THE DELTA METHOD.'
      !              WRITE (MUNIT,*) 'LDELTA: ', LDELTA, ' LRPEAT: ', LRPEAT
      !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !           ENDIF
      IF (Istat/=0) RETURN

      ! --- SINCE 'ISIZE' CAN BE CHANGED BY THE 'DCDLTR' SUBROUTINE, PUT
      ! --- 'ISIZE' INTO THE DATA COMPRESSION HEADER.

      CALL puthol(Ih(1), 12, Isize)

      ! --- IF 'BASE' IS NOT SPECIFIED ON INPUT TO 'DCDLTR' SUBROUTINE,
      ! --- PLACE COMPUTED 'BASE' FROM 'DCDLTR' INTO HEADER ARRAY 'IH'

      IF (.NOT.Lbase) THEN

         rbase = Base

         !           DO 300 I=1,6
         DO i = 1, 4
            CALL gethol(ibase, i, ibyte)
            CALL puthol(Ih(1), i + 15, ibyte)
         END DO

      END IF

   END IF

   ! --- SIGNIFICANT DIGIT COMPRESSION BEGINS HERE. BE SURE TO CHECK IF
   ! --- THE DATA WAS PREVIOUSLY COMPRESSED USING THE REPEAT SCHEME. IF
   ! --- THE REPEAT SCHEME WAS USED, COMPRESS THE 'ICMVAL' ARRAY OUTPUT
   ! --- FROM THE REPEAT SCHEME, OTHERWISE COMPRESS THE INPUT ARRAY 'R'.

   IF (lsigdt) THEN

      ibbyte = 1

      IF (lrpeat) THEN
         CALL dcsd3r(real(Icmval), nr2, Icmval, Ncmval, Kcmval, ibbyte, Istat)
      ELSE
         CALL dcsd3r(R, Nr, Icmval, Ncmval, Kcmval, ibbyte, Istat)
      END IF

      !           IF (LDEBUG) THEN
      !              WRITE (MUNIT,*) 'ERROR OCCURRED WHILE COMPRESSING DATA'
      !              WRITE (MUNIT,*) 'USING THE SIGNIFICANT DIGITS METHOD'
      !              WRITE (MUNIT,*) 'LSIGDT: ', LSIGDT, ' LRPEAT: ', LRPEAT
      !              WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !           ENDIF
      IF (Istat/=0) THEN
      END IF

   END IF

   ! --- RETURN TO CALLING PROGRAM WITH COMPRESSION INFORMATION.

END SUBROUTINE dcreal
