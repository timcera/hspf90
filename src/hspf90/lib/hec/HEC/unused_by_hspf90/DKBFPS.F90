SUBROUTINE dkbfps(Ih, Ibyte, Ipos, Ib, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ih
   INTEGER(KIND=INT32), INTENT(IN) :: Ibyte
   INTEGER(KIND=INT32), INTENT(OUT) :: Ipos
   INTEGER, INTENT(INOUT), DIMENSION(2058) :: Ib
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: jbyte
   INTEGER, SAVE :: juniq
   INTEGER :: n, ntt
   EXTERNAL seekf, writf
   !
   ! End of declarations
   !

   !     POSITION FOR BUFFERED READ OR WRITE

   !     IH- FILE HANDLE
   !     IBYTE- BYTE POSITION TO POSITION FILE TO 1=FIRST BYTE IN FILE
   !     IPOS- RESULANT BYTE POSITION AFTER OPERATION

   ! >>>>>>> NOTE: IBYTE AND IPOS MUST BE I*4 <<<<<<
   !               IF CALLED WITH IBYTE EQ 0 RETURNS CURRENT POSITION
   !                                    EQ -1 POSITIONS TO EOF
   !     IB- BUFFER USED TO READ
   !        MUST BE (# OF BYTES/2) + 10   IN LENGTH(16 BIT WORDS)
   !        MUST BE PRE SET BY CALL TO PCOPEN
   !        DO NOT CHANGE AFTER FIRST USE !!!!!!
   !     ISTAT- RETURN STATUS  0= OK
   !                          .NE.0 = ERROR

   !      IB(1)- UNIQUE FLAG SET AFTER FIRST USE
   !      IB(2)- START WORD OF TRANSFER AREA
   !      IB(3)- TOTAL WORDS IN BUFFER
   !      IB(4)- OUT BYTE POINTER
   !      IB(5)- IN BYTE POINTER (NEXT FREE BYTE)
   !      IB(6)- READ/WRITE FLAG 1=READ/-1=WRITE
   !      IB(7)- ACTUAL FILE BYTE LOC OF CURRENT BUFFER
   !      IB(8)- IH FILE HANDLE
   !      IB(9)- LENGTH OF TRANSFER AREA IN BYTES
   !      IB(10)- STARTING BYTE LOCATION OF TRANSFER AREA

   DATA juniq/3566/

   !     TEST FOR INIT OF BUFFER

   IF (Ib(1)/=juniq) THEN

      Istat = -3
      RETURN
   END IF

   !     CHECK FOR WRITE BUFFER

   IF (Ib(6) < 0) THEN

      !     CHECK FOR NON-EMPTY BUFFER

      IF (Ib(5) > Ib(4)) THEN
         n = Ib(5) - Ib(4)
         CALL writf(Ih, Ib(Ib(2)), n, Istat, ntt)
         IF (n/=ntt) THEN
            Istat = -1
            RETURN
         END IF
      END IF
   END IF

   !     PROCESS

   IF (Ibyte > 0) THEN
      jbyte = Ibyte - 1
      CALL seekf(Ih, 0, jbyte, Ipos, Istat)
      IF (Istat/=0) RETURN

      !     WRITE(*,*)' READF JS,NT ',JS,NT

      !     UPDATE NEW BUFFER POINTERS
      Ib(5) = Ib(10)
      Ib(4) = Ib(10)

      !     CHECK FOR IBYTE LT 1

   ELSE IF (Ibyte == 0) THEN
      jbyte = 0
      CALL seekf(Ih, 1, jbyte, Ipos, Istat)
      IF (Istat/=0) RETURN

   ELSE IF (Ibyte == -1) THEN
      !     FIND END-OF-FILE
      CALL seekf(Ih, 2, jbyte, Ipos, Istat)
      IF (Istat/=0) RETURN

      !     WRITE(*,*)(IB(IP),IP=1,10)

   ELSE IF (Ibyte == -2) THEN
      !       * return the file address corresponding to the buffer position
      jbyte = 0
      CALL seekf(Ih, 1, jbyte, Ipos, Istat)
      IF (Istat/=0) RETURN
      Ipos = Ipos - Ib(5) + Ib(4)
   END IF
   Ipos = Ipos + 1
   Istat = 0
END SUBROUTINE dkbfps
