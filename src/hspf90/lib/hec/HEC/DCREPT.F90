SUBROUTINE dcrept(R1, Nr1, R2, Nr2, I1, Ni1, Ki1, Istat)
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
   INTEGER, INTENT(INOUT) :: Ki1
   REAL, INTENT(IN), DIMENSION(*) :: R1
   INTEGER, INTENT(IN) :: Nr1
   REAL, INTENT(OUT), DIMENSION(*) :: R2
   INTEGER, INTENT(OUT) :: Nr2
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Ki1) :: I1
   INTEGER, INTENT(OUT) :: Ni1
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, istbit, nbits, nwords
   REAL :: rsav
   EXTERNAL bits
   !
   ! End of declarations
   !

   ! --- THIS SUBROUTINE IS USED TO COMPRESS REAL DATA ARRAYS USING
   ! --- THE REPEAT VALUE DATA COMPRESSION SCHEME

   !     LOGICAL LDEBUG

   !     INTEGER*6 I1(KI1)

   !     COMMON / DCDBUG / LDEBUG, MUNIT

   ! --- INITIALIZE 'ISTAT' TO ZERO BEFORE EXECUTING SUBROUTINE

   Istat = 0

   ! --- WRITE OUT SUBROUTINE NAME AND VERSION # IF 'LDEBUG' IS ACTIVE

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'SUBROUTINE DCREPT (VERSION # 1.02)'
   !        WRITE (MUNIT,*) 'DATA COMPRESSION - REPEAT VALUE SCHEME'
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- CHECK INPUT ARRAY FOR ZERO OR NEGATIVE NUMBER OF ELEMENTS

   !        IF (LDEBUG) THEN
   !           WRITE (MUNIT,*) ' '
   !           WRITE (MUNIT,*) 'INPUT ARRAY R1 HAS NO ELEMENTS !!'
   !           WRITE (MUNIT,*) '# VALS: ', NR1, ' ISTAT: ', ISTAT
   !        ENDIF
   IF (Nr1 <= 0) Istat = -1401

   ! --- IF LDEBUG ACTIVE, PRINT TRACE OF SUBROUTINE INPUT

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DCREPT - INPUT ARRAY R1 - NELMS:', NR1
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R1, NR1 )
   !     ENDIF

   ! --- NOW COMPRESS THE 'R1' ARRAY USING REPEAT VALUE DATA COMPRESSION.

   Nr2 = 1
   rsav = R1(1)
   R2(Nr2) = rsav

   CALL bits(I1(1), 1, 0, .FALSE.)

   istbit = 2

   DO i = istbit, Nr1

      IF (R1(i) == rsav) THEN
         CALL bits(I1(1), i, 1, .FALSE.)
      ELSE
         CALL bits(I1(1), i, 0, .FALSE.)
         Nr2 = Nr2 + 1
         R2(Nr2) = R1(i)
      END IF

      rsav = R1(i)

   END DO

   ! --- COMPUTE THE NUMBER OF INTEGER WORDS REQUIRED TO STORE ALL OF THE
   ! --- COMPRESSION BITS. ALSO, COMPUTE NUMBER OF BITS THAT WILL BE ACTIVE
   ! --- IN THE LAST INTEGER WORD.

   nbits = mod(Nr1, (NCpw * 8))

   IF (nbits == 0) THEN
      nwords = Nr1 / (NCpw * 8)
   ELSE
      nwords = Nr1 / (NCpw * 8) + 1
   END IF

   Ni1 = nwords

   ! --- IF DEBUG IS ACTIVE, PRINT OUT TRACE OF REPEAT COUNT STATISTICS

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'COMPRESSION DATA LENGTH (WORDS): ', NWORDS
   !        WRITE (MUNIT,*) 'ACTIVE BITS IN LAST WORD (BITS): ', NBITS
   !        WRITE (MUNIT,*) 'COMPRESSION DATA LENGTH (BITS):  ', NR1
   !        WRITE (MUNIT,*) ' '
   !     ENDIF

   ! --- IF LDEBUG ACTIVE, PRINT TRACE OF COMPRESSED OUTPUT

   !     IF (LDEBUG) THEN
   !        WRITE (MUNIT,*) ' '
   !        WRITE (MUNIT,*) 'DCREPT - OUTPUT ARRAY R2 - NELMS:', NR2
   !        WRITE (MUNIT,*) ' '
   !        CALL PRTARY ( R2, NR2 )
   !     ENDIF

END SUBROUTINE dcrept
