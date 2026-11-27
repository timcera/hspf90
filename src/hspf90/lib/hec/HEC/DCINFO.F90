SUBROUTINE dcinfo(Ih, Nh, Ibgelm, Nelms, Istwrd, Nwords, Ibbyte)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: &
         NCpw
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: NCHARS = 5
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ih
   INTEGER, INTENT(IN) :: Nh
   INTEGER, INTENT(IN) :: Ibgelm
   INTEGER(KIND=INT32), INTENT(IN) :: Nelms
   INTEGER, INTENT(OUT) :: Istwrd
   INTEGER, INTENT(OUT) :: Nwords
   INTEGER, INTENT(OUT) :: Ibbyte
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(5) :: chead
   CHARACTER(1) :: cvar
   INTEGER :: i, ibit, ibyt, ienbyt, ienwrd, ireman, isize, iskm, istat, ivers, jskm, nbytes
   INTEGER, DIMENSION(NCHARS) :: istbyt
   LOGICAL :: ldelta, lrpeat, lsigdt
   EXTERNAL gethol
   !
   ! End of declarations
   !

   !     COMMON / DCDBUG / LDEBUG, MUNIT
   !     LOGICAL LDEBUG

   !     INTEGER*3 NELMS

   ! --- TURN ON THE DEBUG OPTION IF ISTAT IS SET TO -999,
   ! --- THEN RESET ISTAT TO 0

   istat = 0

   ! --- CHECK TO SEE IF NUMBER OF INPUT ELEMENTS IS LESS THAN OR EQUAL
   ! --- TO ZERO. IF SO, PRINT ERROR MESSAGE AND RETURN.

   IF (Nelms <= 0) THEN
      istat = -1201
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'NUMBER OF INPUT ELEMENTS LESS THAN 1 '
      !           WRITE (MUNIT,*) 'NELMS:    ', NELMS, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- CHECK TO SEE IF THE HEADER HAS BEEN PASSED. IF NH IS LESS THAN
   ! --- OR EQUAL TO ZERO, PRINT ERROR MESSAGE AND RETURN.

   IF (Nh <= 0) THEN
      istat = -1202
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'NUMBER OF ELEMENTS IN HEADER IS LESS '
      !           WRITE (MUNIT,*) 'THAN OR EQUAL TO ZERO.'
      !           WRITE (MUNIT,*) 'NH: ', NH, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- IF SPECIFIED BEGINNING ELEMENT IS LESS THAN OR EQUAL TO ZERO,
   ! --- PRINT ERROR MESSAGE AND RETURN TO CALLING PROGRAM.

   IF (Ibgelm <= 0) THEN
      istat = -1203
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'NUMBER OF INPUT ELEMENTS LESS THAN 1 '
      !           WRITE (MUNIT,*) 'NELMS:    ', NELMS, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- GET THE SECOND BYTE OF THE COMPRESSION HEADER AND VERIFY
   ! --- THAT THE COMPRESSION SCHEME VERSION NUMBER IS VALID.

   CALL gethol(Ih, 2, ivers)

   IF (ivers/=16) THEN
      istat = -1204
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID DATA COMPRESSION VERSION'
      !           WRITE (MUNIT,*) 'IVERS:  ', IVERS, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- INITIALIZE THE CHEAD ARRAY WHICH REPRESENTS ASCII CHARACTERS
   ! --- FOUND IN THE DATA COMPRESSION HEADER.

   chead(1) = "C"
   chead(2) = "D"
   chead(3) = "S"
   chead(4) = "R"
   chead(5) = "E"

   ! --- CHECK THE FIRST BYTE OF EACH SECTION OF THE COMPRESSION HEADER
   ! --- FOR THE CORRECT ASCII CHARACTER. IF WRONG CHARACTER IS FOUND,
   ! --- PRINT ERROR MESSAGE AND RETURN TO CALLING PROGRAM.

   istbyt(1) = 1

   DO i = 1, NCHARS

      CALL gethol(Ih, istbyt(i), nbytes)
      cvar = char(nbytes)

      IF (cvar/=chead(i)) THEN
         istat = -1205
         !        IF (LDEBUG) THEN
         !           WRITE (MUNIT,*) 'INVALID DATA COMPRESSION HEADER'
         !           WRITE (MUNIT,*) 'CVAR: ', CVAR, ' ISTAT: ', ISTAT
         !        ENDIF
         RETURN
      END IF

      ibyt = istbyt(i) + 2
      CALL gethol(Ih, ibyt, nbytes)
      IF (i < NCHARS) THEN
         istbyt(i + 1) = istbyt(i) + nbytes
      END IF

   END DO

   ! --- HEADER IS INTACT, SO DETERMINE WHICH COMPRESSION SCHEMES ARE USED

   lrpeat = .FALSE.
   ldelta = .FALSE.
   lsigdt = .FALSE.

   CALL gethol(Ih, 4, iskm)
   jskm = iskm

   DO i = 7, 0, -1
      ibit = jskm / 2**i
      IF (ibit/=0) THEN
         jskm = mod(jskm, 2**i)
         IF (jskm == 0) lrpeat = .TRUE.
         IF (jskm == 1) ldelta = .TRUE.
         IF (jskm == 2) lsigdt = .TRUE.
      END IF
   END DO

   ! --- IF INFORMATION ON THE REPEAT SCHEME IS REQUESTED, THE ENTIRE
   ! --- ARRAY MUST BE UNCOMPRESSED BEFORE DETERMINING LOCATION OF IBGELM.
   ! --- THEREFORE PRINT MESSAGE THAT THIS IS NOT IMPLEMENTED.

   IF (lrpeat) THEN
      istat = -1206
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'DCINFO IS NOT IMPLEMENTED FOR '
      !           WRITE (MUNIT,*) 'THE REPEAT COUNT SCHEME.      '
      !           WRITE (MUNIT,*) 'ISKM: ', ISKM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- IF REQUESTING INFORMATION ON AN INVALID COMPRESSION TECHNIQUE,
   ! --- PRINT ERROR MESSAGE AND RETURN TO THE CALLING PROGRAM.

   IF (.NOT.ldelta .AND. .NOT.lsigdt) THEN
      istat = -1207
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) 'INVALID DATA COMPRESSION METHOD'
      !           WRITE (MUNIT,*) 'ISKM: ', ISKM, ' ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- GET ISIZE FOR THE DATA COMPRESSION SCHEME USED

   IF (ldelta) THEN
      CALL gethol(Ih, istbyt(2) + 3, isize)
   ELSE IF (lsigdt) THEN
      CALL gethol(Ih, istbyt(3) + 3, isize)
   END IF

   ! --- USING ISIZE AND IBGELM, CALCULATE THE STARTING INTEGER WORD
   ! --- WHERE COMPRESSION INFORMATION LIVES.

   Ibbyte = Ibgelm * isize - isize + 1

   ireman = mod(Ibbyte, NCpw)

   IF (ireman == 0) THEN
      Istwrd = Ibbyte / NCpw
   ELSE
      Istwrd = Ibbyte / NCpw + 1
   END IF

   ! --- NOW CALCULATE THE NUMBER OF INTEGER WORDS REQUIRED TO CONTAIN
   ! --- NELMS OF COMPRESSED DATA FOR THE DELTA OR SIGNIFICANT DIGIT
   ! --- SCHEMES

   nbytes = Nelms * isize

   ienbyt = Ibbyte + nbytes - 1

   ireman = mod(ienbyt, NCpw)

   IF (ireman == 0) THEN
      ienwrd = ienbyt / NCpw
   ELSE
      ienwrd = ienbyt / NCpw + 1
   END IF

   Nwords = ienwrd - Istwrd + 1

   ! --- RETURN TO CALLING PROGRAM WITH LOCATION AND QUANTITY OF BYTES USED
   ! --- TO STORE THE COMPRESSED DATA.

END SUBROUTINE dcinfo
