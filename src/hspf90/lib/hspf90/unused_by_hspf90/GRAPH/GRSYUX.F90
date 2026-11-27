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
   !     one character at a time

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

   !     all other systems except PRIME with DISSPLA use for GKS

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
      lxpos = nxpos
      lypos = nypos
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
   INTEGER :: errind, i, n, ol, wsid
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

   !     get workstation id
   n = 1
   CALL gqacwk(n, errind, ol, wsid)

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
      END IF
   END DO

END FUNCTION anglen


SUBROUTINE prmeta(Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine does special processing when a DISSPLA meta file
   !     is to be the graphics output on the PRIME computer.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RETCOD - error code from opening workstation (0-all ok)

   !     + + + END SPECIFICATIONS + + +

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


!kmf  commented out gesc for use with gligks Jun 2, 1999

!kmf  SUBROUTINE   GESC
!kmf I                 (FCTID, LIDR, IDR, MLODR,
!kmf O                  LODR, ODR)

!     + + + PURPOSE + + +
!     Serves as a dummy routine to replace the routine which allows
!     access to special graphics features specific to PRIOR's implemen-
!     tation of GKS.

!     + + + DUMMY ARGUMENTS + + +
!kmf  INTEGER      FCTID, LIDR, MLODR, LODR
!kmf  CHARACTER*80 IDR(10), ODR(10)

!     + + + ARGUMENT DEFINITIONS + + +
!     FCTID - PRIOR escape function identifier
!     LIDR  - dimension of the input data record array
!     IDR   - input data record
!     MODR  - maximum length of the output data record
!     LODR  - number of array elements occupied in the output data record
!     ODR   - output data record

!     + + + END SPECIFICATIONS + + +

!kmf  RETURN
!kmf  END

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
   !     Oct 2001 - kmf - reordered FILL otions in parmgli.seq
   !     so that patterns plotted correspond to the pattern names
   !     which use a positive index number.  For now, keep this
   !     dummy routine.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PATTRN - pattern id number

   !     + + + END SPECIFICATIONS + + +

   !     to be replaced summer '94,
   !     temp hard code conversions of fill patterns
   !kmf  reordered FILL options in parmgli.seq so that
   !kmf  patterns correspond to order number (positive value).
   !kmf  k
   !kmf  IF (PATTRN.EQ.3) THEN
   !kmf    PATTRN = -1
   !kmf  ELSE IF (PATTRN.EQ.4) THEN
   !kmf    PATTRN = -2
   !kmf  ELSE IF (PATTRN.EQ.5) THEN
   !kmf    PATTRN = -3
   !kmf  ELSE IF (PATTRN.EQ.6) THEN
   !kmf    PATTRN = -4
   !kmf  ELSE IF (PATTRN.EQ.7) THEN
   !kmf    PATTRN = -5
   !kmf  ELSE IF (PATTRN.EQ.8) THEN
   !kmf    PATTRN = -6
   !kmf  END IF

END SUBROUTINE gsfasx


SUBROUTINE gprec(Il, Ia, Rl, Ra, Sl, Lstr, Str, Mldr, Errind, Ldr, Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Il
   INTEGER, INTENT(IN) :: Mldr
   INTEGER, INTENT(IN), DIMENSION(Il) :: Ia
   INTEGER, INTENT(IN) :: Rl
   REAL, INTENT(IN), DIMENSION(1) :: Ra
   INTEGER, INTENT(IN) :: Sl
   INTEGER, INTENT(IN) :: Lstr
   CHARACTER(80), INTENT(IN) :: Str
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ldr
   CHARACTER(80), INTENT(OUT), DIMENSION(Mldr) :: Datrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Serves as a dummy routine to replace the Pack Data Record
   !     routine used to put data into the packed format that certain
   !     GKS routines need.  (Specifically, used to pack the data
   !     record for the Escape routine GESC.  GESC provides for an
   !     interface to special features of PRIOR GKS that are not
   !     part of the GKS standard.)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + END SPECIFICATIONS + + +

   !     do nothing

END SUBROUTINE gprec


SUBROUTINE gqli(Wtype, Errind, Nlcd, Nskd, Nvld, Nchd, Npkd, Nstd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wtype
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Nlcd
   INTEGER, INTENT(OUT) :: Nskd
   INTEGER, INTENT(OUT) :: Nvld
   INTEGER, INTENT(OUT) :: Nchd
   INTEGER, INTENT(OUT) :: Npkd
   INTEGER, INTENT(OUT) :: Nstd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy version of routine to inquire
   !     number of available logical input devices.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Nlcd = 1
   Nskd = 0
   Nvld = 0
   Nchd = 0
   Npkd = 0
   Nstd = 0

END SUBROUTINE gqli


SUBROUTINE gqchb(Errind, Chbx, Chby)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Chbx
   REAL, INTENT(OUT) :: Chby
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character base vector.  not clear why this is
   !     needed but it is requested.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ERRIND - error indicator
   !     CHBX   - character base vector horizontal component
   !     CHBY   - character base vector vertical component

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn/=3) THEN
      Errind = 8
      EFlag = 1
   ELSE
      Errind = 0
      Chbx = CHarbx
      Chby = CHarby
   END IF

END SUBROUTINE gqchb
