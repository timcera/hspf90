SUBROUTINE dmreal(R, Ibgelm, Nelms, Icmval, Ncmval, Kcmval, Ih, Nh, Istat, Iskm)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: NCHARS = 5
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT), DIMENSION(*) :: R
   INTEGER, INTENT(IN) :: Ibgelm
   INTEGER(KIND=INT32), INTENT(IN) :: Nelms
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Icmval
   INTEGER, INTENT(IN) :: Ncmval
   INTEGER, INTENT(INOUT) :: Kcmval
   INTEGER, INTENT(IN), DIMENSION(*) :: Ih
   INTEGER, INTENT(IN) :: Nh
   INTEGER, INTENT(OUT) :: Istat
   INTEGER, INTENT(IN) :: Iskm
   !
   ! Local variable declarations
   !
   REAL :: base
   CHARACTER(1), DIMENSION(NCHARS) :: cschms
   INTEGER :: i, ibbyte, ibit, iposit, iprec, isize, jskm
   LOGICAL :: lbase, ldelta, lrpeat, lsigdt
   EXTERNAL dcdltr, dcsd3r, gethol
   !
   ! End of declarations
   !

   !     LOGICAL LDEBUG

   !     INTEGER*3 NELMS

   ! --- TURN ON THE DEBUG OPTION IF ISTAT IS SET TO -999,
   ! --- THEN RESET ISTAT TO 0

   !     IF (ISTAT .NE. -999) THEN
   !       LDEBUG = .TRUE.
   !     ELSE
   !       LDEBUG = .FALSE.
   !     ENDIF

   ! --- INITIALIZE ISTAT = 0 TO INDICATE NO EXISTING ERROR CONDITIONS
   ! --- IF ERROR OCCURS ISTAT WILL BE SET NEGATIVE AT LOCATION OF ERROR.

   Istat = 0

   ! --- CHECK FOR A POSITIVE NUMBER OF ELEMENTS TO MODIFY

   IF (Nelms <= 0) THEN
      Istat = -1901
      !        IF (LDEBUG) THEN
      !           WRITE (*,*) 'ISTAT = ',ISTAT
      !           WRITE (*,*) 'NELMS IS LESS THAN OR EQUAL TO 0'
      !           WRITE (*,*) 'COMPRESSION MODIFICATION NOT DONE'
      !        ENDIF
      RETURN
   END IF

   ! --- IF IBGELM (BEGINNING ELEMENT) IS LESS THAN OR EQUAL TO 0,
   ! --- PRINT ERROR MESSAGE AND THEN RETURN

   IF (Ibgelm <= 0) THEN
      Istat = -1902
      !        IF (LDEBUG) THEN
      !           WRITE (*,*) 'ISTAT = ',ISTAT
      !           WRITE (*,*) 'IBGELM IS LESS THAN OR EQUAL TO 0'
      !           WRITE (*,*) 'COMPRESSION MODIFICATION NOT DONE'
      !        ENDIF
      RETURN
   END IF

   ! --- CHECK TO SEE IF THE HEADER ARRAY HAS BEEN PASSED TO THE
   ! --- SUBROUTINE BY CHECKING THE VALUE FOR 'NH'. IF 'NH' IS ZERO
   ! --- OR LESS, PRINT ERROR MESSAGE AND RETURN.

   IF (Nh <= 0) THEN
      Istat = -1903
      !        IF (LDEBUG) THEN
      !           WRITE (*,*) 'ISTAT = ',ISTAT
      !           WRITE (*,*) 'NH IS LESS THAN OR EQUAL TO 0'
      !           WRITE (*,*) 'COMPRESSION MODIFICATION NOT DONE'
      !        ENDIF
      RETURN
   END IF

   ! --- IF THE NUMBER OF COMPRESSED DATA VALUES (NCMVAL) IS LESS THAN
   ! --- OR EQUAL TO ZERO, PRINT ERROR MESSAGE AND THEN RETURN

   IF (Ncmval <= 0) THEN
      Istat = -1904
      !        IF (LDEBUG) THEN
      !           WRITE (*,*) 'ISTAT = ',ISTAT
      !           WRITE (*,*) 'NCMVAL IS LESS THAN OR EQUAL TO 0'
      !           WRITE (*,*) 'COMPRESSION MODIFICATION NOT DONE'
      !        ENDIF
      RETURN
   END IF

   ! --- INITIALIZE THE HEADER SCHEME INDICATORS

   cschms(1) = "C"
   cschms(2) = "D"
   cschms(3) = "S"
   cschms(4) = "R"

   ! --- NEXT CHECK THE INTEGRITY OF THE HEADER ARRAY

   DO i = 1, NCHARS
      iposit = Ih(i + 1) - 1
      IF (char(Ih(iposit))/=cschms(iposit)) THEN
         Istat = -1905
         !           IF (LDEBUG) THEN
         !              WRITE (*,*) 'ISTAT = ', ISTAT
         !              WRITE (*,*) 'HEADER ARRAY APPEARS TO BE CORRUPTED'
         !              WRITE (*,*) 'COMPRESSION MODIFICATION NOT DONE'
         !           ENDIF
         RETURN
      END IF
   END DO

   ! --- HEADER IS INTACT, SO DETERMINE WHICH COMPRESSION SCHEMES ARE USED

   jskm = Iskm

   lrpeat = .FALSE.
   ldelta = .FALSE.
   lsigdt = .FALSE.

   DO i = 7, 0, -1
      ibit = jskm / 2**i
      IF (ibit/=0) THEN
         jskm = mod(jskm, 2**i)
         IF (jskm == 0) lrpeat = .TRUE.
         IF (jskm == 1) ldelta = .TRUE.
         IF (jskm == 2) lsigdt = .TRUE.
      END IF
   END DO

   ! --- IF THE REPEAT SCHEME IS USED BY ITSELF OR IN CONJUCTION WITH
   ! --- ONE OF THE OTHER SCHEMES, DON'T DO COMPRESSED DATA MODIFICATION.

   IF (lrpeat) THEN
      Istat = -1906
      !        IF (LDEBUG) THEN
      !           WRITE (*,*) 'ISTAT = ',ISTAT
      !           WRITE (*,*) 'DMREAL DOES NOT SUPPORT THE'
      !           WRITE (*,*) 'REPEAT METHOD OF DATA COMPRESSION'
      !        ENDIF
      RETURN
   END IF

   ! --- IF THE REMAINING SCHEMES HAVE NOT BEEN SELECTED, PRINT ERROR
   ! --- MESSAGE AND RETURN

   IF (.NOT.ldelta .AND. .NOT.lsigdt) THEN
      Istat = -1907
      !        IF (LDEBUG) THEN
      !           WRITE (*,*) 'ISTAT = ',ISTAT
      !           WRITE (*,*) 'SCHEME NOT RECOGNIZED'
      !           WRITE (*,*) 'COMPRESSED DATA MODIFICATION NOT DONE'
      !        ENDIF
      RETURN
   END IF

   ! --- IF DELTA SCHEME IS SELECTED, COMPRESS THE NEW DATA AND RETURN
   ! --- TO CALLING PROGRAM.

   IF (ldelta) THEN

      CALL gethol(Ih(1), 13, iprec)

      IF (lbase) THEN
         CALL gethol(Ih(1), 13, iprec)
      ELSE
         base = 0.0
      END IF

      CALL dcdltr(R(Ibgelm), Nelms, iprec, base, lbase, Icmval, Ncmval, Kcmval, ibbyte, isize, &
            & Istat)
      RETURN

   END IF

   ! --- IF SIGNIFICANT DIGITS SCHEME IS SELECTED, COMPRESS THE NEW DATA
   ! --- AND RETURN TO THE CALLING PROGRAM.

   IF (lsigdt) CALL dcsd3r(R(Ibgelm), Nelms, Icmval, Ncmval, Kcmval, ibbyte, Istat)

   ! --- RETURN TO THE CALLING PROGRAM

END SUBROUTINE dmreal
