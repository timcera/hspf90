SUBROUTINE dkbfrd(Ih, Cl, Nl, Ib, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: IOOK = 0, IEOF = -1
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ih
   CHARACTER(*), INTENT(OUT) :: Cl
   INTEGER, INTENT(OUT) :: Nl
   INTEGER, INTENT(OUT), DIMENSION(2058) :: Ib
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, idead, ii, imax, is, j, js, m, n, nt
   INTEGER, EXTERNAL :: indxi
   INTEGER, SAVE :: jcr, jlf, juniq
   LOGICAL :: llf
   EXTERNAL chrblk, holchr, readf
   !
   ! End of declarations
   !

   !     READ IN A SINGLE LINE USING BUFFER

   !     CL- LINE TO BE RETURNED
   !     NL- LENGTH OF RETURNED LINE
   !     IB- BUFFER
   !     ISTAT- RETURN STATUS  IOOK
   !                           IEOF
   !                           IEOT
   !                           BUFFER NOT INITIALIZED = -3

   !      IB(1)- UNIQUE FLAG SET AFTER FIRST USE
   !      IB(2)- START WORD OF TRANSFER AREA
   !      IB(3)- TOTAL WORDS IN BUFFER
   !      IB(4)- OUT BYTE POINTER (NEXT BYTE TO READ)
   !      IB(5)- IN BYTE POINTER  (NEXT BYTE TO WRITE)
   !      IB(6)- READ/WRITE FLAG  1=READ, -1=WRITE
   !      IB(7)- NEW BUFFER LOADED TO PERFORM OPERATION(-1=NO,ELSE NT)
   !      IB(8)- IH FILE HANDLE
   !      IB(9)- LENGTH OF TRANSFER AREA IN BYTES
   !      IB(10)- STARTING BYTE LOCATION OF TRANSFER AREA

   DATA juniq/3566/
   DATA jcr, jlf/13, 10/

   !     TEST FOR INIT OF BUFFER

   Cl = " "
   IF (Ib(1)/=juniq) THEN

      Istat = -3
      RETURN
   END IF

   !     SET OLD BUFFER FLAG

   !     PROCESS
   Ib(7) = -1
   !     NEW LINE
   is = 1
   Nl = 0
   imax = len(Cl)
   GOTO 200

   !     LOAD NEW BUFFER

   100 CALL readf(Ih, Ib(Ib(2)), Ib(9), js, nt)

   Ib(7) = nt

   !     CHECK FOR EOF
   IF (nt <= 0) THEN
      Istat = IEOF
      RETURN
   END IF

   !     UPDATE NEW BUFFER POINTERS
   Ib(5) = Ib(10) + nt

   !     WRITE(*,*)(IB(IP),IP=1,10)
   Ib(4) = Ib(10)

   !     CHECK FOR EMPTY BUFFER

   200 IF (Ib(4) >= Ib(5)) GOTO 100

   !     LOOK FOR A LF CHAR IN BUFFER

   i = indxi(Ib, Ib(4), Ib(5) - 1, jlf)

   !     Look for an end of file (cntl-Z)
   IF (i == 0) THEN
      i = indxi(Ib, Ib(4), Ib(5) - 1, 26)
      IF (i > 0) i = i + 1
   END IF

   IF (i == 0) THEN
      !     NO LF CHAR - PARTIAL LINE OR EMPTY
      i = Ib(5) - 1
      !     CHECK FOR CR AS LAST CHAR IN BUFFER

      ii = indxi(Ib, i, i, jcr)
      IF (ii == 0) THEN
         idead = 0
      ELSE
         idead = 1
      END IF
      llf = .FALSE.

   ELSE

      !     FOUND LF IN BUFFER

      llf = .TRUE.
      !     CHECK IF AT FIRST CHAR POSITION IN TRANSFER AREA
      IF (i == Ib(10)) THEN
         idead = 1
      ELSE
         idead = 2
      END IF
   END IF
   !     WRITE(*,*)' IB(4),I ,IS,NL,IDEAD',IB(4),I,IS,NL,IDEAD
   !     CHECK FOR ROOM IN LINE

   n = imax - is + 1
   !     N=MAX0(0,N)
   m = i - Ib(4) - idead + 1
   !     M=MAX0(0,M)
   j = min0(n, m) - 1
   IF (j >= 0) THEN
      CALL holchr(Ib, Ib(4), j + 1, Cl(is:), 1)
      is = is + j + 1
   END IF
   Nl = Nl + m
   Ib(4) = i + 1

   !     SPLIT BACK IF NO LF YET

   IF (.NOT.llf) GOTO 100

   !     SET FLAG IF MORE CHAR IN LINE THAN CAN FIT
   !     IF(M.GT.N) KK=1

   IF (is <= imax) THEN
      n = imax - is + 1
      !     BLANK TAIL OF LINE
      CALL chrblk(Cl(is:))
   END IF
   Istat = IOOK

END SUBROUTINE dkbfrd
