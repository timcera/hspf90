SUBROUTINE dhinit(Base, Ibase, Nbase, Ih, Nh, Iprec, Isize, Iskm, Nbits, Nbytes, Nelms, Istat, &
      & Lbase, Ldelta, Lsigdt)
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
   REAL, INTENT(INOUT) :: Base
   INTEGER(KIND=INT32), INTENT(INOUT) :: Ibase
   INTEGER, INTENT(OUT) :: Nbase
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ih
   INTEGER, INTENT(OUT) :: Nh
   INTEGER, INTENT(OUT) :: Iprec
   INTEGER, INTENT(IN) :: Isize
   INTEGER, INTENT(INOUT) :: Iskm
   INTEGER, INTENT(OUT) :: Nbits
   INTEGER, INTENT(OUT) :: Nbytes
   INTEGER(KIND=INT32), INTENT(INOUT) :: Nelms
   INTEGER, INTENT(OUT) :: Istat
   LOGICAL, INTENT(INOUT) :: Lbase
   LOGICAL, INTENT(IN) :: Ldelta
   LOGICAL, INTENT(IN) :: Lsigdt
   !
   ! Local variable declarations
   !
   INTEGER :: i, ibyte, ireman, ivers, lb, ntmp
   EXTERNAL gethol, puthol
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG, LHEAD

   !     INTEGER*3 NELMS

   !     INTEGER*6 IH(*), IBASE

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF DEBUG OPTION IS ON

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DHINIT (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION HEADER - INITIALIZATION'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   Istat = 0

   ivers = 16
   Nbytes = 8

   CALL puthol(Ih, 1, ichar("C"))

   CALL puthol(Ih, 2, ivers)
   CALL puthol(Ih, 3, Nbytes)
   CALL puthol(Ih, 4, Iskm)

   CALL gethol(Nelms, 1, ntmp)
   CALL puthol(Ih, 5, ntmp)
   CALL gethol(Nelms, 2, ntmp)
   CALL puthol(Ih, 6, ntmp)
   CALL gethol(Nelms, 3, ntmp)
   CALL puthol(Ih, 7, ntmp)

   CALL gethol(Nelms, 4, ntmp)
   CALL puthol(Ih, 8, ntmp)
   !     CALL PUTHOL ( IH, 8, 0 )

   ! --- THIS PORTION OF THE DATA COMPRESSION HEADER IS RESERVED FOR THE
   ! --- DELTA SCHEME.

   ivers = 16
   Nbytes = 13

   IF (Ldelta) THEN
      !           IF ( LDEBUG ) THEN
      !              WRITE (MUNIT,*) ' '
      !              WRITE (MUNIT,*) 'UNACCEPTABLE ISIZE FOR THE DELTA SCHEME'
      !              WRITE (MUNIT,*) 'ISIZE MUST EQUAL 1 OR 2 FOR THIS SCHEME'
      !              WRITE (MUNIT,*) 'ISIZE: ', ISIZE, ' ISTAT: ', ISTAT
      !              WRITE (MUNIT,*) ' '
      !           ENDIF
      IF (Isize <= -1 .OR. Isize >= 3) Istat = -1801
   END IF

   CALL puthol(Ih, 9, ichar("D"))
   CALL puthol(Ih, 10, ivers)
   CALL puthol(Ih, 11, Nbytes)
   CALL puthol(Ih, 12, Isize)

   ! --- ADD BIAS TO 'IPREC' SO THAT IT IS POSITIVE FOR CALL TO 'PUTHOL'

   Iprec = Iprec + 10
   CALL puthol(Ih, 13, Iprec)
   Iprec = Iprec - 10

   IF (Lbase) THEN
      lb = 1
   ELSE
      lb = 0
   END IF

   CALL puthol(Ih, 14, lb)

   !     NBASE = 6
   Nbase = 4

   CALL puthol(Ih, 15, Nbase)

   DO i = 1, Nbase
      IF (Lbase) THEN
         CALL gethol(Ibase, i, ibyte)
         CALL puthol(Ih(1), i + 15, ibyte)
      ELSE
         CALL puthol(Ih(1), i + 15, 0)
      END IF
   END DO

   ! --- THIS PORTION OF THE DATA COMPRESSION HEADER IS RESERVED FOR THE
   ! --- SIGNIFICANT DIGITS SCHEME.

   ivers = 16
   Nbytes = 4

   !        IF ( LDEBUG ) THEN
   !           WRITE (MUNIT,*) ' '
   !           WRITE (MUNIT,*) 'UNACCEPTABLE ISIZE FOR THE SIGNIFICANT'
   !           WRITE (MUNIT,*) 'DIGITS SCHEME. ISIZE MUST EQUAL 2 FOR'
   !           WRITE (MUNIT,*) 'THIS SCHEME.'
   !           WRITE (MUNIT,*) 'ISIZE: ', ISIZE, ' ISTAT: ', ISTAT
   !           WRITE (MUNIT,*) ' '
   !        ENDIF
   IF (Lsigdt .AND. Isize/=2) Istat = -1802

   CALL puthol(Ih, 22, ichar("S"))
   CALL puthol(Ih, 23, ivers)
   CALL puthol(Ih, 24, Nbytes)
   CALL puthol(Ih, 25, Isize)

   ! --- THE LAST PORTION OF THE DATA COMPRESSION HEADER IS RESERVED FOR
   ! --- THE REPEAT COUNT METHOD OF DATA COMPRESSION. THIS SECTION IS
   ! --- PLACED LAST BECAUSE ITS LENGTH CAN VARY WITH AMOUNT OF DATA
   ! --- COMPRESSED.

   ivers = 16
   Nbytes = 7
   Nbits = 0

   CALL puthol(Ih, 26, ichar("R"))
   CALL puthol(Ih, 27, ivers)
   CALL puthol(Ih, 28, Nbytes)
   CALL puthol(Ih, 29, Nbits)
   CALL puthol(Ih, 30, 0)
   CALL puthol(Ih, 31, 0)
   CALL puthol(Ih, 32, 0)

   ! --- PLACE AN ASCII 'E' IN THE LAST BYTE OF THE HEADER. THIS MAY BE
   ! --- REPLACED WITH SOME TYPE OF ERROR CHECKING TOTAL LATER ON.

   CALL puthol(Ih, 33, ichar("E"))

   ! --- INITIALIZE 'NH' TO THE NUMBER OF BYTES IN THE HEADER.

   Nh = 33

   ! --- DETERMINE LENGTH OF HEADER ARRAY IN INTEGER WORDS

   ireman = mod(Nh, NCpw)

   IF (ireman == 0) THEN
      Nh = Nh / NCpw
   ELSE
      Nh = Nh / NCpw + 1
   END IF

   ! --- IF DEBUG OPTION IS TURNED ON, PRINT OUT THE HEADER ARRAY 'IH'

   !     IF (LDEBUG) THEN
   !        LHEAD = .TRUE.
   !        CALL PRTWRD ( IH(1), NH, LHEAD )
   !     ENDIF

   !     IF ( LDEBUG ) WRITE (MUNIT,*) ' '

   ! --- RETURN TO THE CALLING MODULE

END SUBROUTINE dhinit
