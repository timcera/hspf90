!

SUBROUTINE gscr(Wkid, Ci, Cr, Cg, Cb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Ci
   REAL, INTENT(IN) :: Cr
   REAL, INTENT(IN) :: Cg
   REAL, INTENT(IN) :: Cb
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set color representation. also set background color if CI=0

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gscr


SUBROUTINE gstxci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text color index individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gstxci


SUBROUTINE gsasf(Lasf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(13) :: Lasf
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set aspect source flags.  really a bad name.  aspect is confusing.
   !     sets flags for the mode of referencing various attributes.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsasf


SUBROUTINE gsfaci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area color index individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsfaci


SUBROUTINE gsmksc(Mszsf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Mszsf
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set marker scale factor

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsmksc


SUBROUTINE gstxp(Txp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Txp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text path

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gstxp


SUBROUTINE gtx(Px, Py, Chars)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Px
   REAL, INTENT(IN) :: Py
   CHARACTER(*), INTENT(IN) :: Chars
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Output graphics text.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gtx


SUBROUTINE gswn(Tnr, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tnr
   REAL, INTENT(IN) :: Xmin
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Ymin
   REAL, INTENT(IN) :: Ymax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set window in world coordinates

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gswn


SUBROUTINE gqln(Errind, Ltype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ltype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire linetype.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqln


SUBROUTINE gqchh(Errind, Chh)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Chh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character heigth

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqchh


SUBROUTINE gqcf(Wtype, Errind, Ncoli, Cola, Npci)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wtype
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ncoli
   INTEGER, INTENT(OUT) :: Cola
   INTEGER, INTENT(OUT) :: Npci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire color facilities

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqcf


SUBROUTINE gqdsp(Devcod, Err, Dcunit, Rx, Ry, Lx, Ly)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Devcod
   INTEGER, INTENT(OUT) :: Err
   INTEGER, INTENT(OUT) :: Dcunit
   REAL, INTENT(OUT) :: Rx
   REAL, INTENT(OUT) :: Ry
   INTEGER, INTENT(OUT) :: Lx
   INTEGER, INTENT(OUT) :: Ly
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire about the display characteristics

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqdsp


SUBROUTINE gselnt(Tnr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tnr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Select normalization transformation.  Define the global
   !     values for the co-ordinate transformations

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gselnt


SUBROUTINE gfa(N, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   REAL, INTENT(IN), DIMENSION(N) :: Px
   REAL, INTENT(IN), DIMENSION(N) :: Py
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     fill area

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gfa


SUBROUTINE gacwk(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     activate the workstation

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gacwk


SUBROUTINE grqlc(Wkid, Lcdnr, Stat, Tnr, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(IN) :: Lcdnr
   INTEGER, INTENT(OUT) :: Stat
   INTEGER, INTENT(OUT) :: Tnr
   REAL, INTENT(OUT) :: Px
   REAL, INTENT(OUT) :: Py
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy version of routine to request locator.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE grqlc


SUBROUTINE gsfai(Index)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area index bundled

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsfai


SUBROUTINE gsfais(Ints)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ints
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area interior style individual.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsfais


SUBROUTINE gsfasi(Styli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Styli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area style index individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsfasi


SUBROUTINE gswkwn(Wkid, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   REAL :: Xmin
   REAL :: Xmax
   REAL :: Ymin
   REAL :: Ymax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set the workstation window and compute scale factors if
   !     possible

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gswkwn


SUBROUTINE gqchxp(Errind, Chxp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   REAL :: Chxp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character expansion factor

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqchxp


SUBROUTINE gqlwsc(Errind, Lwidth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   REAL :: Lwidth
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire linewidth scale factor.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqlwsc


SUBROUTINE gqpmci(Errind, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   INTEGER :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire polymarker color index.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqpmci


SUBROUTINE gschh(Chh)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Chh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character height- in world units.  unclear as to
   !     what this means when the characters are not vertical or
   !     horizontal.  we will convert to device units here
   !     remember only one work station can be open at a time
   !     in this simple version of GKS.  Therefore conversion to
   !     device co-ordinates is always possible!

   !     the information I have on GKS does not make clear which
   !     of the two world values are to be used for character
   !     height!  I assume that the vertical, y, direction is always
   !     used, no matter what the orientation of the text is to be.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gschh


SUBROUTINE gswkvp(Wkid, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   REAL :: Xmin
   REAL :: Xmax
   REAL :: Ymin
   REAL :: Ymax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set the workstation viewport

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gswkvp


SUBROUTINE gqtxfp(Errind, Font, Prec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   INTEGER :: Font
   INTEGER :: Prec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire text font and precision

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqtxfp


SUBROUTINE gqmksc(Errind, Mszsf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   REAL :: Mszsf
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire marker size scale factor

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqmksc


SUBROUTINE gopwk(Wkid, Conid, Wtype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Conid
   INTEGER :: Wtype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     open workstation, that is establish values about the work
   !     station that will be needed later.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gopwk


SUBROUTINE gqplci(Errind, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   INTEGER :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire polyline color index.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqplci


SUBROUTINE gsln(Ltyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ltyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set line type - individual access

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsln


SUBROUTINE gqtxx(Wkid, Px, Py, Str, Errind, Cpx, Cpy, Txexpx, Txexpy)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   REAL :: Px
   REAL :: Py
   CHARACTER(*) :: Str
   INTEGER :: Errind
   REAL :: Cpx
   REAL :: Cpy
   REAL, DIMENSION(4) :: Txexpx
   REAL, DIMENSION(4) :: Txexpy
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     INQUIRE TEXT EXTENT- Finds the end point of the given string
   !     and the rectangle that encloses the string.  All points to
   !     be returned in world co-ordinates.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqtxx


SUBROUTINE gclwk(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     close workstation- that is bring back the orignial video
   !     mode when the workstation was activated.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gclwk


SUBROUTINE gclks
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     stop working with GKS
END SUBROUTINE gclks


SUBROUTINE gslwsc(Lwid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Lwid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set linewidth scale factor- individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gslwsc


SUBROUTINE gclrwk(Wkid, Cofl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Cofl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     clear workstation.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gclrwk


SUBROUTINE gqacwk(N, Errind, Ol, Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: N
   INTEGER :: Errind
   INTEGER :: Ol
   INTEGER :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire number of active work stations.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqacwk


SUBROUTINE gqwks(Wkid, Errind, State)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Errind
   INTEGER :: State
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire workstation state

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqwks


SUBROUTINE gsplci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polyline color index

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsplci


SUBROUTINE gspmci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polymarker color index individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gspmci


SUBROUTINE gqops(Opsta)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Opsta
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire operating state value

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqops


SUBROUTINE gdawk(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     deactivate the workstation.  not clear what this means
   !     in our current context.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gdawk


SUBROUTINE gsvp(Tnr, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Tnr
   REAL :: Xmin
   REAL :: Xmax
   REAL :: Ymin
   REAL :: Ymax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set the viewpoint in normalized device co-ordinates of the
   !     specified normalization transformation.  note:this sets the
   !     relationship between the aspect of the world view and the
   !     aspect of all other representations.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsvp


SUBROUTINE gschxp(Chxp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Chxp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character expansion factor individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gschxp


SUBROUTINE gopks(Errfil, Bufa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errfil
   INTEGER :: Bufa
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     start working with GKS

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gopks


SUBROUTINE gesc(Fctid, Lidr, Idr, Modr, Lodr, Odr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lidr
   INTEGER, INTENT(IN) :: Modr
   INTEGER :: Fctid
   CHARACTER(80), DIMENSION(Lidr) :: Idr
   INTEGER :: Lodr
   CHARACTER(80), DIMENSION(Modr) :: Odr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     ???

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gesc


SUBROUTINE gqchsp(Errind, Chsp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   REAL :: Chsp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character spacing

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqchsp


SUBROUTINE gschsp(Chsp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Chsp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character spacing individual. variable character spacing
   !     not supported

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gschsp


SUBROUTINE gpl(N, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   REAL, DIMENSION(N) :: Px
   REAL, DIMENSION(N) :: Py
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     polyline- plot polyline in world coordinates

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gpl


SUBROUTINE gschup(Chux, Chuy)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Chux
   REAL :: Chuy
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character up vector

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gschup


SUBROUTINE gstxal(Txalh, Txalv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Txalh
   INTEGER :: Txalv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text alignment

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gstxal


SUBROUTINE gstxfp(Font, Prec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Font
   INTEGER :: Prec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text font and precision individual

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gstxfp


SUBROUTINE gqfais(Errind, Ints)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   INTEGER :: Ints
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire fill area interior style.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqfais


SUBROUTINE gqfaci(Errind, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Errind
   INTEGER :: Coli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire fill area color index.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gqfaci


SUBROUTINE ginlc(Wkid, Lcdnr, Tnr, Ipx, Ipy, Pet, Xmin, Xmax, Ymin, Ymax, Ldr, Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Lcdnr
   INTEGER :: Tnr
   REAL :: Ipx
   REAL :: Ipy
   INTEGER :: Pet
   REAL :: Xmin
   REAL :: Xmax
   REAL :: Ymin
   REAL :: Ymax
   INTEGER :: Ldr
   CHARACTER(80) :: Datrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy version of routine to initialize logical input locator.

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE ginlc


SUBROUTINE gsclip(Clsw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Clsw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set clipping indicator

   !     + + + DUMMY ARGUMENTS + + +
END SUBROUTINE gsclip
