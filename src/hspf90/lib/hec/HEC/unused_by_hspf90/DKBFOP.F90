SUBROUTINE dkbfop(Ih, Cname, Ib, Nw, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nw
   INTEGER, INTENT(IN) :: Ih
   REAL, INTENT(IN) :: Cname
   INTEGER, INTENT(OUT), DIMENSION(Nw) :: Ib
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(40) :: cbuff
   CHARACTER(1) :: czero
   INTEGER :: il, j
   INTEGER, SAVE :: juniq
   EXTERNAL chrlnb, openf
   !
   ! End of declarations
   !

   !     OPEN FOR BUFFERED READ OR WRITE

   !     IH- FILE HANDLE
   !     CNAME - FILE NAME TO OPEN
   !     IB- BUFFER USED TO READ
   !        MUST BE (# OF BYTES/2) + 10   IN LENGTH(16 BIT WORDS)
   !        MUST BE PRE SET BY CALL TO PCOPEN
   !        DO NOT CHANGE AFTER FIRST USE !!!!!!
   !     NW - BUFFER SIZE IN WORDS
   !     ISTAT- RETURN STATUS  0= OK
   !                          .NE.0 = ERROR

   !      IB(1)- UNIQUE FLAG SET AFTER FIRST USE
   !      IB(2)- START WORD OF TRANSFER AREA
   !      IB(3)- TOTAL WORDS IN BUFFER
   !      IB(4)- OUT BYTE POINTER
   !      IB(5)- IN BYTE POINTER (NEXT FREE BYTE)
   !      IB(6)- ACTUAL FILE BYTE LOC OF CURRENT BUFFER
   !      IB(7)- ACTUAL FILE BYTE LOC OF CURRENT BUFFER
   !      IB(8)- IH FILE HANDLE
   !      IB(9)- LENGTH OF TRANSFER AREA IN BYTES
   !      IB(10)- STARTING BYTE LOCATION OF TRANSFER AREA

   DATA juniq/3566/

   !     OPEN FILE
   CALL chrlnb(Cname, il)
   j = min0(il, 40)
   cbuff(1:j) = Cname(1:j)
   czero = char(0)
   CALL openf(cbuff(1:j) // czero, 2, Ih, Istat)
   IF (Istat/=0) RETURN
   Ib(1) = juniq
   Ib(2) = 10 + 1
   Ib(3) = Nw
   Ib(6) = 1
   Ib(7) = 0
   Ib(8) = Ih
   Ib(9) = (Ib(3) - Ib(2) + 1) * IWord(7)
   Ib(10) = (Ib(2) - 1) * IWord(7) + 1
   Ib(4) = Ib(10)
   Ib(5) = Ib(10)

   Istat = 0
END SUBROUTINE dkbfop
