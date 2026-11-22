!     These are all parameters for various values in GKS.  They are
!     are used to represent the various numerical valued flags.
!     The first set is claimed to be part of the FORTRAN binding
!     by my source of information for GKS.  The second set is
!     unique to the current GKS interface.  None of these
!     parameters relates to the size of arrays or the limits of
!     numbers.

INTEGER :: gbundl, gindiv, gcondi, galway, gnclip, gclip, &
           ghollo, gsolid, gpattr, ghatch, gahnor, galeft, &
           gacent, garite, gavnor, gatop, gacap, gahalf, &
           gabase, gabott, gright, gleft, gup, gdown, gstrp, gcharp, gstrkp

PARAMETER(gbundl=0, gindiv=1, gcondi=0, galway=1, gnclip=0, gclip=1, &
          ghollo=0, gsolid=1, gpattr=2, ghatch=3, gahnor=0, galeft=1, &
          gacent=2, garite=3, gavnor=0, gatop=1, gacap=2, gahalf=3, &
          gabase=4, gabott=5, gright=0, gleft=1, gup=2, gdown=3, &
          gstrp=0, gcharp=1, gstrkp=2)

!     These are unique to the current interface.  I have violated the
!     6 character limit for names because this system only makes sense
!     with the SVS compiler and that compiler allows long names.

INTEGER :: full, black, blue, green, cyan, red, magenta, yellow, white, &
           darkgray, lightblue, lightgreen, lightcyan, lightred, &
           lightmagenta, lightyellow, brightwhite, dot, plus, &
           asterisk, bigoh, bigx, circle, triangle, square, &
           diamond, hourglass, octagon, inverttriangle, &
           pentagon, hollow, solid, xhatch, hatched, yes, no, &
           hat00, hat45, hat90, hat135, hatsqr, hatsqr45, hatsqr45cutv, hatsqr45cuth

PARAMETER(full=0, black=0, blue=168, green=104, cyan=136, red=40, &
          magenta=200, yellow=56, white=216, darkgray=248, lightblue=120, &
          lightgreen=88, lightcyan=112, lightred=16, lightmagenta=176, &
          lightyellow=48, brightwhite=208, dot=1, plus=2, &
          asterisk=3, bigoh=4, bigx=5, circle=0, triangle=-1, &
          square=-2, diamond=-3, hourglass=-4, octagon=-5, &
          inverttriangle=-6, pentagon=-7, &
          hollow=0, solid=1, xhatch=2, hatched=3, yes=1, no=0, &
          hat00=-1, hat45=-2, hat90=-3, hat135=-4, hatsqr=-5, &
          hatsqr45=-6, hatsqr45cutv=-7, hatsqr45cuth=-8)
