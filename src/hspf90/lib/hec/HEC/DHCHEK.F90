SUBROUTINE dhchek(Istbyt, Ih, Nh, Istat)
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
   INTEGER, INTENT(OUT), DIMENSION(*) :: Istbyt
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ih
   INTEGER, INTENT(IN) :: Nh
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(5) :: chead
   CHARACTER(1) :: cvar
   INTEGER :: i, ibyt, ibyte, ivers, nbytes, ntotal
   LOGICAL :: lhead
   EXTERNAL gethol
   !
   ! End of declarations
   !

   ! --- THIS SUBROUTINE CHECKS THE INTEGRITY OF THE DATA COMPRESSION
   ! --- HEADER - 'ISTAT' IS SET TO -1 WHEN AN ERROR OCCURS AND
   ! --- PROGRAM CONTROL PASSES BACK TO THE CALLING SUBROUTINE

   !     LOGICAL LDEBUG

   !     INTEGER*6 IH(*)

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF DEBUG OPTION IS ON

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DHCHEK (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION HEADER - INTEGRITY CHECK'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- CHECK TO SEE IF THE HEADER HAS BEEN PASSED. IF NH IS LESS THAN
   ! --- OR EQUAL TO ZERO, PRINT ERROR MESSAGE AND RETURN.

   IF (Nh <= 0) THEN
      Istat = -1601
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'NUMBER OF ELEMENTS IN HEADER IS LESS '
      !           WRITE (MUNIT,*) 'THAN OR EQUAL TO ZERO.'
      !           WRITE (MUNIT,*) 'NH: ', NH, ' ISTAT: ', ISTAT
      !           WRITE (MUNIT,*) ' '
      !        ENDIF
      GOTO 100
   END IF

   ! --- CHECK VERSION NUMBERS FOR ALL PORTIONS OF THE DATA COMPRESSION
   ! --- HEADER. DON'T PROCEED UNLESS ALL VERSION NUMBERS ARE VALID.

   ! --- CHECK THE VERSION NUMBER FOR THE DATA COMPRESSION HEADER. IF THE
   ! --- WRONG VERSION IS FOUND, PRINT ERROR MESSAGE AND RETURN.

   CALL gethol(Ih(1), 2, ivers)

   IF (ivers/=16) THEN
      Istat = -1602
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'INVALID DATA COMPRESSION VERSION'
      !           WRITE (MUNIT,*) 'IVERS:  ', IVERS, ' ISTAT: ', ISTAT
      !           WRITE (MUNIT,*) ' '
      !        ENDIF
      GOTO 100
   END IF

   ! --- INITIALIZE THE CHEAD ARRAY WHICH REPRESENTS ASCII CHARACTERS
   ! --- FOUND IN THE DATA COMPRESSION HEADER.

   chead(1) = "C"
   chead(2) = "D"
   chead(3) = "S"
   chead(4) = "R"
   chead(5) = "E"

   ! --- CHECK THE INTEGRITY OF THE DATA COMPRESSION HEADER BY EXAMINING
   ! --- THE FIRST BYTE OF EACH SECTION FOR THE PROPER ASCII CHARACTER.
   ! --- IF THE WRONG CHARACTER IS FOUND, PRINT AN ERROR MESSAGE AND
   ! --- RETURN TO THE CALLING PROGRAM.

   Istbyt(1) = 1

   ntotal = 0

   Loop_1_1: DO i = 1, 5

      CALL gethol(Ih(1), Istbyt(i), ibyte)
      cvar = char(ibyte)

      !     IF (LDEBUG) THEN
      !        WRITE (MUNIT,*) 'LETTER: ', CVAR, CHEAD(I), I
      !     ENDIF

      IF (cvar/=chead(i)) THEN
         Istat = -1603
         !        IF (LDEBUG) THEN
         !           WRITE (MUNIT,*) ' '
         !           WRITE (MUNIT,*) 'CORRUPTED OR INVALID COMPRESSION HEADER'
         !           WRITE (MUNIT,*) 'CHEAD(I): ', CHEAD(I), ' CVAR: ', CVAR
         !           WRITE (MUNIT,*) 'ISTAT: ', ISTAT
         !           WRITE (MUNIT,*) ' '
         !        ENDIF
         EXIT Loop_1_1
      END IF

      ibyt = Istbyt(i) + 2
      CALL gethol(Ih, ibyt, nbytes)
      ntotal = ntotal + nbytes
      !     WRITE (*,*) 'NBYTES: ', NBYTES, ' NTOTAL: ', NTOTAL

      Istbyt(i + 1) = Istbyt(i) + nbytes

   END DO Loop_1_1

   ! --- DETERMINE LENGTH OF HEADER ARRAY IN INTEGER WORDS

   !     IREMAN = MOD(NH, NCPW)

   !     IF ( IREMAN .EQ. 0 ) THEN
   !        NWORDS = NH/NCPW
   !     ELSE
   !        NWORDS = NH/NCPW + 1
   !     ENDIF

   ! --- IF DEBUG OPTION IS TURNED ON, PRINT OUT DATA COMPRESSION HEADER

   100 lhead = .TRUE.

   !     IF (LDEBUG) THEN
   !        CALL PRTWRD ( IH(1), NH, LHEAD )
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

END SUBROUTINE dhchek
