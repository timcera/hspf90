!

SUBROUTINE angtxa(Xpos, Ypos, Len, Str, Hv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN) :: Xpos
   REAL, INTENT(IN) :: Ypos
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str
   INTEGER, INTENT(IN) :: Hv
   !
   ! Local variable declarations
   !
   INTEGER :: errind, i, llen, n, ol, wsid
   INTEGER, EXTERNAL :: lenstr
   REAL :: lxpos, lypos, nxpos, nypos
   REAL, DIMENSION(4) :: txexpx, txexpy
   EXTERNAL gqacwk, gqtxx, gtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine to write out character*1 graphics strings
   !     one character at a time. Special version for the PRIME with
   !     DISSPLA to compensate for bugs.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPOS   - x-coordinate of position to start writing string
   !     YPOS   - y-coordinate of position to start writing string
   !     LEN    - length of character*1 array
   !     STR    - character*1 array for graphics output
   !     HV     - 1-horizontal lettering,   2- vertical lettering

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +
   !     (none)

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +

   !     + + + END SPECIFICATIONS + + +

   !     for PRIME because of GKS bug
   !     special treatment for vertical lettering
   !     get workstation id
   n = 1
   CALL gqacwk(n, errind, ol, wsid)
   !     initialize local positions
   lxpos = Xpos
   lypos = Ypos
   !     get length of character string
   llen = lenstr(Len, Str)
   DO i = 1, llen
      CALL gtx(lxpos, lypos, Str(i))
      !       get next characters coordinates
      CALL gqtxx(wsid, lxpos, lypos, Str(i), errind, nxpos, nypos, txexpx, txexpy)
      IF (Hv == 1) THEN
         !         horizontal lettering
         lxpos = nxpos
         lypos = Ypos
      ELSE
         lxpos = Xpos
         lypos = lypos + (nypos - lypos) * 1.5
      END IF
   END DO

END SUBROUTINE angtxa


FUNCTION anglen(Len, Cbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   REAL :: anglen
   CHARACTER(1), DIMENSION(Len) :: Cbuf
   !
   ! Local variable declarations
   !
   INTEGER :: errind, i, iy, n, ol, wsid
   REAL :: lxp, lyp, nxpos, nypos
   REAL, DIMENSION(4) :: txexpx, txexpy
   EXTERNAL gqacwk, gqtxx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine computes the length of a character string in world
   !     corrdinates using GKS routines.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - length of character string
   !     CBUF   - character string to be plotted

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     special treatment for vertical lettering
   !     get workstation id
   n = 1
   CALL gqacwk(n, errind, ol, wsid)

   iy = 0
   lyp = 0.0
   lxp = 0.0
   anglen = 0.0
   !     WRITE(FE,*) ' Before and after concatenation points, x then y.'

   DO i = 1, Len
      CALL gqtxx(wsid, lxp, lyp, Cbuf(i), errind, nxpos, nypos, txexpx, txexpy)
      !       WRITE(FE,*) LXP,NXPOS,LYP,NYPOS

      IF (nxpos - lxp > nypos - lyp) THEN
         !         horizontal text
         anglen = nxpos - lxp + anglen
         lxp = nxpos
      ELSE
         !         vertical text
         anglen = nypos - lyp + anglen
         lyp = nypos
         iy = 1
      END IF
   END DO

   !       On PRIME and writing vertical
   IF (iy == 1) anglen = anglen * 1.5

END FUNCTION anglen


SUBROUTINE prmeta(Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: ci
   CHARACTER(10) :: cnew
   INTEGER, SAVE :: cnt
   CHARACTER(6) :: cold
   INTEGER(KIND=INT16) :: ecode, len, olen
   INTEGER :: just, lenf, olenf
   CHARACTER(1), DIMENSION(4) :: str
   EXTERNAL carvar, cnam$$, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine does special processing when a DISSPLA meta file
   !     is to be the graphics output on the PRIME computer.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RETCOD - error code from opening workstation (0-all ok)

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA cnt/0/

   !     + + + END SPECIFICATIONS + + +

   cnt = cnt + 1
   lenf = 4
   just = 1
   CALL intchr(cnt, lenf, just, olenf, str)
   CALL carvar(olenf, str, olenf, ci)
   cold = "POPFIL"
   cnew = cold // ci
   len = 10
   olen = 6
   CALL cnam$$(cold, olen, cnew, len, ecode)
   Retcod = ecode

END SUBROUTINE prmeta


SUBROUTINE pcgrgt(Gpage, Gmode)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Gpage
   INTEGER, INTENT(OUT) :: Gmode
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     dummy routine to emulate getting
   !     the graphics mode on the PC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GPAGE - graphics page
   !     GMODE - graphics mode

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE pcgrgt


SUBROUTINE pcgrst(Gpage, Gmode)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Gpage
   INTEGER, INTENT(IN) :: Gmode
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     dummy routine to emulate setting
   !     the graphics mode on the PC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GPAGE - graphics page
   !     GMODE - graphics mode

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE pcgrst


SUBROUTINE gsfasx(Pattrn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Pattrn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set pattern after checking for conversion in value assoc with name

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PATTRN - pattern id number

   !     + + + END SPECIFICATIONS + + +

   !     to be replaced summer '94,
   !     temp hard code conversions of fill patterns

END SUBROUTINE gsfasx
