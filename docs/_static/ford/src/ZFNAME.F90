SUBROUTINE zfname(Cin, Cname, Nname, Lexist)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(64), INTENT(IN) :: Cin
   CHARACTER(64), INTENT(OUT) :: Cname
   INTEGER, INTENT(OUT) :: Nname
   LOGICAL, INTENT(OUT) :: Lexist
   !
   ! Local variable declarations
   !
   INTEGER :: ibeg, iend
   EXTERNAL chrflb
   !
   ! End of declarations
   !

   !     Add machine dependent extensions to form DSS file name
   !     Determine if the file exists in the current directory

   !     Written by Bill Charley, HEC, May 1990

   !     Expect that "cin" is a character string of length 64, and that the
   !     file name is complete and case sensitive (to support Linux).  This
   !     function used to try and correct incomplete file names, this is no
   !     longer done.

   CALL chrflb(Cin, ibeg, iend)
   IF (iend <= 0) THEN
      Cname = " "
      Lexist = .FALSE.
      RETURN
   END IF

   Nname = iend - ibeg + 5

   Cname = trim(Cin)

   INQUIRE(FILE=trim(Cname), EXIST=Lexist)

END SUBROUTINE zfname
