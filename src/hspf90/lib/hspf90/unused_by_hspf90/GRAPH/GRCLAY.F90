!

SUBROUTINE gperfl(Fee)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Fee
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds the Fortran unit number for the GKS error
   !     file to the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FEE    - Fortran unit number for GKS error file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   FE = Fee

END SUBROUTINE gperfl


SUBROUTINE ggerfl(Fee)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Fee
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the Fortran unit number for the GKS error
   !     file from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FEE    - Fortran unit number for GKS error file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Fee = FE

END SUBROUTINE ggerfl


SUBROUTINE gpdvty(Dvtype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dvtype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the output device type in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DVTYPE - output device category
   !              1 - screen
   !              2 - printer (impact and laser)
   !              3 - plotter
   !              4 - meta file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   DEvtyp = Dvtype

END SUBROUTINE gpdvty


SUBROUTINE ggdvty(Dvtype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Dvtype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current output device type
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DVTYPE - output device category
   !              1 - screen
   !              2 - printer (impact and laser)
   !              3 - plotter
   !              4 - meta file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Dvtype = DEvtyp

END SUBROUTINE ggdvty


SUBROUTINE gpdvcd(Dvcode)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dvcode
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the output device code in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DVCODE - device code, GKS system dependent number for the
   !              output device, DEVTYP, from the TERM.DAT file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   DEvcod = Dvcode

END SUBROUTINE gpdvcd


SUBROUTINE ggdvcd(Dvcode)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Dvcode
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current output device code
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DVCODE - device code, GKS system dependent number for the
   !              output device, DEVTYP, from the TERM.DAT file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Dvcode = DEvcod

END SUBROUTINE ggdvcd


SUBROUTINE gptitl(Title)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(240), INTENT(IN) :: Title
   !
   ! Local variable declarations
   !
   INTEGER :: l240
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the plot title in the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TITLE  - title for the plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l240 = 240
   CALL cvarar(l240, Title, l240, TItl)

END SUBROUTINE gptitl


SUBROUTINE ggtitl(Title)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(240), INTENT(OUT) :: Title
   !
   ! Local variable declarations
   !
   INTEGER :: l240
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current plot title from the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TITLE  - title for the plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l240 = 240
   CALL carvar(l240, TItl, l240, Title)

END SUBROUTINE ggtitl


SUBROUTINE gpmtfl(Gdmtpl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Gdmtpl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds the meta file Fortran unit number to the
   !     plotting COMMON block, CPLTV.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GDMTPL - Fortran unit number for the graphics output file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   MTplut = Gdmtpl

END SUBROUTINE gpmtfl


SUBROUTINE ggmtfl(Gdmtpl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Gdmtpl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the meta file Fortran unit number from the
   !     plotting COMMON block, CPLTV.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GDMTPL - Fortran unit number for the graphics output file

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Gdmtpl = MTplut

END SUBROUTINE ggmtfl


SUBROUTINE gppage(Xpg, Ypg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xpg
   REAL, INTENT(IN) :: Ypg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the horizontal and vertical page size in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPG    - horizontal page size in inches
   !     YPG    - vertical page size in inches

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   XPage = Xpg
   YPage = Ypg

END SUBROUTINE gppage


SUBROUTINE ggpage(Xpg, Ypg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Xpg
   REAL, INTENT(OUT) :: Ypg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current horizontal and vertical page size
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPG    - horizontal page size in inches
   !     YPG    - vertical page size in inches

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Xpg = XPage
   Ypg = YPage

END SUBROUTINE ggpage


SUBROUTINE gporig(Xorig, Yorig)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xorig
   REAL, INTENT(IN) :: Yorig
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the horizontal and vertical position of the
   !     origin in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XORIG - horizontal position of origin in inches
   !     YORIG - vertical position of origin in inches

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   XPhys = Xorig
   YPhys = Yorig

END SUBROUTINE gporig


SUBROUTINE ggorig(Xorig, Yorig)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Xorig
   REAL, INTENT(OUT) :: Yorig
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current horizontal and vertical position
   !     of the origin from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XORIG - horizontal position of origin in inches
   !     YORIG - vertical position of origin in inches

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Xorig = XPhys
   Yorig = YPhys

END SUBROUTINE ggorig


SUBROUTINE gplsiz(Ltrsiz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Ltrsiz
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the lettering height in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LTRSIZ - height of lettering in inches

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   SIzel = Ltrsiz

END SUBROUTINE gplsiz


SUBROUTINE gglsiz(Ltrsiz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Ltrsiz
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current lettering height from the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LTRSIZ - height of lettering in inches

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ltrsiz = SIzel

END SUBROUTINE gglsiz


SUBROUTINE gpledg(Gloclg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(2) :: Gloclg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the location of the legend into the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GLOCLG - location of legend as fraction of XLEN and YLEN
   !              from origin (values between 0.0 and 1.0)
   !              -2.0 - no legend
   !              -1.0 - legend in upper left corner (default location)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   LOclgd(1) = Gloclg(1)
   LOclgd(2) = Gloclg(2)

END SUBROUTINE gpledg


SUBROUTINE ggledg(Gloclg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT), DIMENSION(2) :: Gloclg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the location of the legend from the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GLOCLG - location of legend as fraction of XLEN and YLEN
   !              from origin (values between 0.0 and 1.0)
   !              -2.0 - no legend
   !              -1.0 - legend in upper left corner (default location)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Gloclg(1) = LOclgd(1)
   Gloclg(2) = LOclgd(2)

END SUBROUTINE ggledg


SUBROUTINE gpbvfg(Badflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(4) :: Badflg
   !
   ! Local variable declarations
   !
   INTEGER :: l4
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the bad value flag for the bottom, top, left,
   !     and right of the plot in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BADFLG - bad value flag for bottom, top, left, and right of plot
   !              1 - clip, plot at point going off scale
   !              2 - skip, leave blank
   !              3 - plot arrow pointing off scale, don't connect lines
   !              4 - ignore, connect good points

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   CALL copyi(l4, Badflg, BValfg)

END SUBROUTINE gpbvfg


SUBROUTINE ggbvfg(Badflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(4) :: Badflg
   !
   ! Local variable declarations
   !
   INTEGER :: l4
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current bad value flag for the bottom, top,
   !     left, and right of the plot from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BADFLG - bad value flag for bottom, top, left, and right of plot
   !              1 - clip, plot at point going off scale
   !              2 - skip, leave blank
   !              3 - plot arrow pointing off scale, don't connect lines
   !              4 - ignore, connect good points

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   CALL copyi(l4, BValfg, Badflg)

END SUBROUTINE ggbvfg


SUBROUTINE gpblnk(Gblnki)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(4) :: Gblnki
   !
   ! Local variable declarations
   !
   INTEGER :: l4
   EXTERNAL copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts into the CPLTV common block the corners of a
   !     rectangle within which nothing is to be plotted.  This is useful
   !     to keep pen plotters from putting holes in paper when too many
   !     zeros are in the data or when a text block is not to have any
   !     data in it.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GBLNKI - min-max on y-axis and min-max on x-axis for box for
   !              no plotting

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   CALL copyr(l4, Gblnki, BLnkit)

END SUBROUTINE gpblnk


SUBROUTINE ggblnk(Gblnki)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT), DIMENSION(4) :: Gblnki
   !
   ! Local variable declarations
   !
   INTEGER :: l4
   EXTERNAL copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets from the CPLTV common block the corners of a
   !     rectangle within which nothing is to be plotted.  This is useful
   !     to keep pen plotters from putting holes in paper when too many
   !     zeros are in the data or when a text block is not to have any
   !     data in it.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GBLNKI - min-max on y-axis and min-max on x-axis for box for
   !              no plotting

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   CALL copyr(l4, BLnkit, Gblnki)

END SUBROUTINE ggblnk


SUBROUTINE gpctxt(Ctext)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(120), INTENT(IN) :: Ctext
   !
   ! Local variable declarations
   !
   INTEGER :: l120
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the extra text to be placed on the plot in the
   !     CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CTEXT  - text to be placed on plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l120 = 120
   CALL cvarar(l120, Ctext, l120, CTxt)

END SUBROUTINE gpctxt


SUBROUTINE ggctxt(Ctext)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(120), INTENT(OUT) :: Ctext
   !
   ! Local variable declarations
   !
   INTEGER :: l120
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the extra text to be placed on the plot
   !     from the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CTEXT  - text to be placed on plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l120 = 120
   CALL carvar(l120, CTxt, l120, Ctext)

END SUBROUTINE ggctxt


SUBROUTINE gpntxt(Numchr, Chrlin)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numchr
   INTEGER, INTENT(IN) :: Chrlin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the number of extra characters to plot and the
   !     number of characters per line in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NUMCHR - number of characters to use (up to 120)
   !     CHRLIN - characters per line

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   NChr = Numchr
   CPr = Chrlin

END SUBROUTINE gpntxt


SUBROUTINE ggntxt(Numchr, Chrlin)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Numchr
   INTEGER, INTENT(OUT) :: Chrlin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the number of extra characters to plot and the
   !     number of characters per line from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NUMCHR - number of characters to use (up to 120)
   !     CHRLIN - characters per line

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Numchr = NChr
   Chrlin = CPr

END SUBROUTINE ggntxt


SUBROUTINE gpftxt(Frxtxt, Frytxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Frxtxt
   REAL, INTENT(IN) :: Frytxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the horizontal and vertical position of the
   !     extra text to be placed on the plot in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FRXTXT - fraction (0.0-1.0) of YLEN for upper left corner of text
   !     FRYTXT - fraction (0.0-1.0) of XLEN for upper left corner of text

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   FXt = Frxtxt
   FYt = Frytxt

END SUBROUTINE gpftxt


SUBROUTINE ggftxt(Frxtxt, Frytxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Frxtxt
   REAL, INTENT(OUT) :: Frytxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current horizontal and vertical position of
   !     the extra text to be placed on the plot from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FRXTXT - fraction (0.0-1.0) of YLEN for upper left corner of text
   !     FRYTXT - fraction (0.0-1.0) of XLEN for upper left corner of text

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Frxtxt = FXt
   Frytxt = FYt

END SUBROUTINE ggftxt


SUBROUTINE gpxloc(Xwloc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(4) :: Xwloc
   !
   ! Local variable declarations
   !
   INTEGER :: l4
   EXTERNAL copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the location of the upper left and lower right
   !     corners of the X-window for the plot in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XWLOC  - location of upper left and lower right corners of X-window
   !              for plot as fractions of the monitor size (needed only for
   !              screen output on systems running X11)
   !              XWLOC(1) - fraction of horizontal distance for upper left corner
   !              XWLOC(2) - fraction of vertical distance for upper left corner
   !              XWLOC(3) - fraction of horizontal distance for lower left corner
   !              XWLOC(4) - fraction of vertical distance for lower left corner

   !     + + + PARAMETERS + + +

   !     + + + COMMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   CALL copyr(l4, Xwloc, XWinlc)

END SUBROUTINE gpxloc


SUBROUTINE ggxloc(Xwloc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT), DIMENSION(4) :: Xwloc
   !
   ! Local variable declarations
   !
   INTEGER :: l4
   EXTERNAL copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current location of the upper left and lower
   !     right corners of the X-window for the plot from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XWLOC  - location of upper left and lower right corners of X-window
   !              for plot as fractions of the monitor size (needed only for
   !              screen output on systems running X11)
   !              XWLOC(1) - fraction of horizontal distance for upper left corner
   !              XWLOC(2) - fraction of vertical distance for upper left corner
   !              XWLOC(3) - fraction of horizontal distance for lower left corner
   !              XWLOC(4) - fraction of vertical distance for lower left corner

   !     + + + PARAMETERS + + +

   !     + + + COMMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   CALL copyr(l4, XWinlc, Xwloc)

END SUBROUTINE ggxloc


SUBROUTINE gplbcl(Lbclr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lbclr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds the color for the axes, labels, and title
   !     to the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LBCLR    - Code for color for axes, labels and title
   !                0-black, 1-white

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   LBcolr = Lbclr

END SUBROUTINE gplbcl


SUBROUTINE gglbcl(Lbclr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Lbclr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the color for the axes, labels, and title
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LBCLR    - Code for color for axes, labels and title
   !                0-black, 1-white

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Lbclr = LBcolr

END SUBROUTINE gglbcl
