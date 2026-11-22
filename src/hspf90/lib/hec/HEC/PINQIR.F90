SUBROUTINE pinqir(Cinstr, Cpram, Npram)
   IMPLICIT NONE
   INCLUDE 'PINT.H'
   INCLUDE 'PCHAR.H'
   INCLUDE 'PLFLAG.H'
   INCLUDE 'PNUMS.H'
   INCLUDE 'PFILES.H'
   INCLUDE 'PTAB.H'
   !
   ! COMMON variable declarations
   !
   LOGICAL :: LPsetp, LTabex
   COMMON /plset / LPsetp
   COMMON /tabexi/ LTabex
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cinstr
   CHARACTER(*) :: Cpram
   INTEGER, INTENT(OUT) :: Npram
   !
   ! Local variable declarations
   !
   CHARACTER(10) :: cstr
   INTEGER :: istat, k
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PINQIR' RECALLS THE VARIOUS FLAGS PREAD
   !        USES.  THE NAME OF THE FLAG IS SENT, ALONG WITH
   !        THE VALUE THE FLAG IS TO BE SET TO, AND THE NUMBER
   !        OF CHARACTERS IN THE INSTRUCTION.

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PLFLAG
   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PTAB

   IF (len(Cinstr) >= 3) THEN
      IF (Cinstr(1:4) == "LOGF") THEN

         IF (.NOT.(LLog)) GOTO 300
         GOTO 200
      ELSE IF (Cinstr(1:4) == "LOGN") THEN

         Npram = ILog
         RETURN
      ELSE IF (Cinstr(1:4) == "ECHO") THEN

         IF (.NOT.(LEcho)) GOTO 300
         GOTO 200
      ELSE IF (Cinstr(1:4) == "PROM") THEN

         Npram = NPromt
         k = len(Cpram)
         IF (Npram < k) k = Npram
         Cpram = CPromt(1:k)
         RETURN
      ELSE IF (Cinstr(1:4) == "BECH") THEN

         IF (.NOT.(LBecho)) GOTO 300
         GOTO 200
      ELSE IF (Cinstr(1:4) == "TERM") THEN

         IF (CTrmty == "???") THEN
            !        CALL TRMTYP (0,CTRMTY)
         END IF
         Npram = 3
         GOTO 100
      ELSE
         IF (Cinstr(1:4) == "FUNC") GOTO 100
         IF (Cinstr(1:4) == "MACR" .OR. Cinstr(1:3) == "RUN") THEN

            IF (.NOT.(LMacro .OR. LRun)) GOTO 300
            GOTO 200
         ELSE IF (Cinstr(1:4) == "MENU") THEN

            IF (.NOT.(LMenu)) GOTO 300
            GOTO 200
         ELSE IF (Cinstr(1:4) == "LEAR") THEN

            IF (.NOT.(LLearn)) GOTO 300
            GOTO 200
         ELSE IF (Cinstr(1:4) == "SCRE") THEN

            IF (.NOT.(LScn)) GOTO 300
            GOTO 200
         ELSE IF (Cinstr(1:4) == "KBLI") THEN

            IF (.NOT.(LKblin)) GOTO 300
            GOTO 200
         ELSE IF (Cinstr(1:4) == "CCOM") THEN

            Cpram(1:1) = CSpl(1:1)
            RETURN
         ELSE IF (Cinstr(1:4) == "BOOT") THEN

            !     Check to see if the macro file begins with a bootstrap
            IF (.NOT.LMacop) THEN
               IF (IMac == -1) GOTO 300
               IF (CMacfl(1:2) == "  ") GOTO 300
               OPEN(UNIT = IMac, FILE=CMacfl, STATUS="OLD", IOSTAT=istat, ERR=300)
               IF (istat/=0) GOTO 300
               LMacop = .TRUE.
            END IF
            REWIND IMac
            READ(IMac, 99001, END=300) cstr
            99001 FORMAT(a)
            IF (cstr(1:9)/="BOOTSTRAP") GOTO 300
            GOTO 200
         END IF
      END IF
   END IF

   WRITE(IDsp, 99002) Cinstr
   99002 FORMAT(" PSET - ILLEGAL PARAMETER ", a)
   RETURN

   100 IF (.NOT.(LFun)) GOTO 300

   200 Cpram = "ON"
   Npram = 2
   RETURN

   300 Cpram = "OFF"
   Npram = 3

END SUBROUTINE pinqir
