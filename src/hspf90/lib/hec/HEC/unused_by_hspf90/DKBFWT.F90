SUBROUTINE dkbfwt(Ih, Cl, Ib, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: NCHEOL = 2
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ih
   REAL, INTENT(INOUT) :: Cl
   INTEGER, INTENT(OUT), DIMENSION(2058) :: Ib
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(2) :: cend
   INTEGER, SAVE :: icr, ilf, juniq
   INTEGER :: ilast, is, j, m, n, ntt
   LOGICAL, SAVE :: lfirst
   EXTERNAL chrhol, chrlnb, writf
   !
   ! End of declarations
   !

   !     WRITE A SINGLE LINE TO IH USING BUFFER

   !     IH- FILE HANDLE
   !     CL- LINE TO BE RETURNED
   !     IB- BUFFER USED TO WRITE
   !        MUST BE (# OF BYTES/2) + 10   IN LENGTH(16 BIT WORDS)
   !        MUST BE PRE SET BY CALL TO PCOPEN
   !        DO NOT CHANGE AFTER FIRST USE !!!!!!
   !     ISTAT- RETURN STATUS  0= OK
   !                          -1= DISK FULL
   !                          -3= BUFFER NOT INITIALIZED

   !      IB(1)- UNIQUE FLAG SET AFTER FIRST USE
   !      IB(2)- START WORD OF TRANSFER AREA
   !      IB(3)- TOTAL WORDS IN BUFFER
   !      IB(4)- OUT BYTE POINTER
   !      IB(5)- IN BYTE POINTER (NEXT FREE BYTE)
   !      IB(6)- READ/WRITE FLAG 1=READ/-1=WRITE
   !      IB(7)- RESERVED
   !      IB(8)- IH FILE HANDLE
   !      IB(9)- LENGTH OF TRANSFER AREA IN BYTES
   !      IB(10)- STARTING BYTE LOCATION OF TRANSFER AREA

   !     PARAMETER (NCHEOL=1)

   DATA juniq/3566/
   DATA icr, ilf/13, 10/
   DATA lfirst/.TRUE./

   IF (lfirst) THEN
      lfirst = .FALSE.
      cend(1:1) = char(icr)
      cend(2:2) = char(ilf)
      !     CEND(1:1)=CHAR(ILF)
   END IF

   !     TEST FOR INIT OF BUFFER

   IF (Ib(1)/=juniq) THEN

      Istat = -3
      RETURN
   END IF

   !     NEW LINE
   is = 1
   !     SET WRITE FLAG
   Ib(6) = -1
   Loop_1_1: DO

      !     CHECK FOR ROOM IN BUFFER FOR LINE AND ICR + ILF

      CALL chrlnb(Cl, n)
      n = n - is + 1 + NCHEOL
      m = Ib(9) - (Ib(5) - Ib(4))
      j = min0(n, m) - 1
      !     write(*,1)(IB(K),K=1,10)
      !1    FORMAT(1X,10I7)
      CALL chrhol(Cl(is:is + j), 1, j + 1, Ib, Ib(5))

      !     ------ CASE 1 -- ROOM TO SPARE
      IF (n < m) THEN
         !     STUFF ICR AND ILF AND GO ON
         CALL chrhol(cend, 1, NCHEOL, Ib, Ib(5) + n - NCHEOL)
         Ib(5) = Ib(5) + n
         Istat = 0
         !     write(*,1)(IB(K),K=1,10)
         RETURN

         !     ------ CASE 2 -- ROOM FOR PART OF LINE ONLY
      ELSE IF (n > m + NCHEOL) THEN
         !     DUMP BUFFER, MOVE POINTER AND RECYCLE
         CALL writf(Ih, Ib(Ib(2)), Ib(9), Istat, ntt)
         IF (Ib(9)/=ntt) THEN
            Istat = -1
            RETURN
         END IF
         Ib(5) = Ib(10)
         is = is + j + 1
         CYCLE

         !     ------ CASE 3 -- ROOM FOR ICR & ILF EXACTLY
      ELSE IF (n == m) THEN
         !     STUFF ICR AND ILF, DUMP BUFFER AND GO ON
         CALL chrhol(cend, 1, NCHEOL, Ib, Ib(5) + n - NCHEOL)
         CALL writf(Ih, Ib(Ib(2)), Ib(9), Istat, ntt)
         IF (Ib(9)/=ntt) THEN
            Istat = -1
            RETURN
         END IF
         Ib(5) = Ib(10)
         RETURN

         !     ------ CASE 4 -- ROOM FOR ICR ONLY
      ELSE IF (n == m + 1) THEN
         !     STUFF ICR, DUMP BUFFER, STUFF ILF AND RETURN
         ilast = Ib(10) + Ib(9) - 1
         CALL chrhol(cend(1:1), 1, 1, Ib, ilast)
         CALL writf(Ih, Ib(Ib(2)), Ib(9), Istat, ntt)
         IF (Ib(9)/=ntt) THEN
            Istat = -1
            RETURN
         END IF
         CALL chrhol(cend(2:2), 1, 1, Ib, Ib(10))
         Ib(5) = Ib(10) + 1
         RETURN

         !     ------ CASE 5 -- ROOM FOR LINE BUT NOT ICR AND ILF
      ELSE IF (n == m + NCHEOL) THEN
         !     DUMP BUFFER, STUFF ICR AND ILF AND RETURN
         CALL writf(Ih, Ib(Ib(2)), Ib(9), Istat, ntt)
         IF (Ib(9)/=ntt) THEN
            Istat = -1
            RETURN
         END IF
         CALL chrhol(cend, 1, NCHEOL, Ib, Ib(10))
         Ib(5) = Ib(10) + NCHEOL
         RETURN

      END IF
      EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE dkbfwt
