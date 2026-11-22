SUBROUTINE durept(R1, Nr1, R2, Nr2, I1, Ni1, Istat)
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
   REAL, INTENT(OUT), DIMENSION(*) :: R1
   INTEGER, INTENT(IN) :: Nr1
   REAL, INTENT(IN), DIMENSION(*) :: R2
   INTEGER, INTENT(INOUT) :: Nr2
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: I1
   INTEGER, INTENT(INOUT) :: Ni1
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, icount, iset, nbits, nwords
   REAL :: rsav
   EXTERNAL bits
   !
   ! End of declarations
   !

   ! --- THIS SUBROUTINE IS USED TO UNCOMPRESS REAL DATA ARRAYS USING
   ! --- THE REPEAT VALUE DATA COMPRESSION SCHEME

   !     LOGICAL LDEBUG

   !     INTEGER*6 I1(*)

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF 'LDEBUG' IS ACTIVE

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DUREPT (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA UNCOMPRESSION - REPEAT VALUE METHOD'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- CHECK INPUT ARRAY 'R2' FOR ZERO OR NEGATIVE NUMBER OF ELEMENTS

   IF (Nr2 <= 0) THEN
      Istat = -2201
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'NUMBER OF ARRAY ELEMENTS NR2 NOT POSITIVE'
      !           WRITE (MUNIT,*) 'NR2: ', NR2, '  ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- IF 'LDEBUG' ACTIVE, PRINT TRACE OF INPUT ARRAY 'R2'

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DUREPT - INPUT ARRAY R2 - NELMS:', NR2
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R2, NR2 )
   !     ENDIF

   ! --- CHECK INPUT ARRAY 'I1' FOR ZERO OR NEGATIVE NUMBER OF ELEMENTS

   IF (Ni1 <= 0) THEN
      Istat = -2202
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'NUMBER OF ARRAY ELEMENTS NI1 NOT POSITIVE'
      !           WRITE (MUNIT,*) 'NI1: ', NI1, '  ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- THE TOTAL NUMBER OF UNCOMPRESSED DATA ELEMENTS SHOULD BE PASSED
   ! --- IN 'NR1' FROM THE CALLING PROGRAM. CHECK THAT 'NR1' IS POSITIVE

   IF (Nr1 <= 0) THEN
      Istat = -2203
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'NUMBER OF ARRAY ELEMENTS NR1 NOT POSITIVE'
      !           WRITE (MUNIT,*) 'NR1: ', NR1, '  ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- COMPUTE THE NUMBER OF INTEGER WORDS REQUIRED TO STORE THE
   ! --- COMPRESSION BIT INFORMATION. ALSO, COMPUTE THE NUMBER OF ACTIVE
   ! --- BITS IN THE LAST INTEGER WORD.

   nbits = mod(Nr1, (NCpw * 8))

   IF (nbits == 0) THEN
      nwords = Nr1 / (NCpw * 8)
   ELSE
      nwords = Nr1 / (NCpw * 8) + 1
   END IF

   ! --- IF DEBUG IS ACTIVE, PRINT OUT TRACE OF REPEAT COUNT STATISTICS

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'COMPRESSION DATA LENGTH (WORDS): ', NWORDS
   !        WRITE (MUNIT,*) 'ACTIVE BITS IN LAST WORD (BITS): ', NBITS
   !        WRITE (MUNIT,*) 'COMPRESSION DATA LENGTH (BITS):  ', NR1
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- CHECK TO SEE IF ALL COMPRESSION INFORMATION HAS BEEN PASSED

   IF (Ni1 < nwords) THEN
      Istat = -2204
      !        IF (LDEBUG) THEN
      !           WRITE (MUNIT,*) ' '
      !           WRITE (MUNIT,*) 'COMPRESSION INFORMATION MISSING'
      !           WRITE (MUNIT,*) 'NI1: ', NI1, '  NWORDS: ', NWORDS
      !           WRITE (MUNIT,*) 'ISTAT: ', ISTAT
      !        ENDIF
      RETURN
   END IF

   ! --- NOW UNCOMPRESS THE DATA USING THE REPEAT VALUE METHOD

   R1(1) = R2(1)
   icount = 1

   DO i = 2, Nr1

      rsav = R1(i - 1)

      CALL bits(I1(1), i, iset, .TRUE.)

      IF (iset == 0) THEN
         icount = icount + 1
         R1(i) = R2(icount)
      ELSE
         R1(i) = rsav
      END IF

   END DO

   ! --- IF DEBUG IS ACTIVE, PRINT TRACE OF UNCOMPRESSED OUTPUT ARRAY 'R1'

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DUREPT - OUTPUT ARRAY R1 - NELMS:', NR1
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R1, NR1 )
   !     ENDIF

END SUBROUTINE durept
