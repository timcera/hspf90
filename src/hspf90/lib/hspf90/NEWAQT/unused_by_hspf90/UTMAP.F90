!

SUBROUTINE mapini(Cnmaps, Cmapde, Cmapbr, Cintac, Cmpnmf, Cmpnmc, Csfcol, Cufcol, Csbcol, Cubcol, &
      & Cbackc, Cmpnms, Crlat, Crlng, Clsize, Ccurma, Cbasna, Clegfl, Cbasey, Cbasex, &
      & Clgsiz, Clegco, Ccmsid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cnmaps
   INTEGER, INTENT(IN) :: Cmapde
   INTEGER, INTENT(IN) :: Cmapbr
   INTEGER, INTENT(IN) :: Cintac
   INTEGER, INTENT(IN), DIMENSION(Cnmaps) :: Cmpnmf
   INTEGER, INTENT(IN), DIMENSION(Cnmaps) :: Cmpnmc
   INTEGER, INTENT(IN) :: Csfcol
   INTEGER, INTENT(IN) :: Cufcol
   INTEGER, INTENT(IN) :: Csbcol
   INTEGER, INTENT(IN) :: Cubcol
   INTEGER, INTENT(IN), DIMENSION(2) :: Cbackc
   REAL, INTENT(IN), DIMENSION(Cnmaps) :: Cmpnms
   REAL, INTENT(IN), DIMENSION(2, Cnmaps) :: Crlat
   REAL, INTENT(IN), DIMENSION(2, Cnmaps) :: Crlng
   REAL, INTENT(IN) :: Clsize
   INTEGER, INTENT(IN) :: Ccurma
   CHARACTER(64), INTENT(IN), DIMENSION(Cnmaps) :: Cbasna
   INTEGER, INTENT(IN), DIMENSION(Cnmaps) :: Clegfl
   REAL, INTENT(IN), DIMENSION(Cnmaps) :: Cbasey
   REAL, INTENT(IN), DIMENSION(Cnmaps) :: Cbasex
   REAL, INTENT(IN), DIMENSION(Cnmaps) :: Clgsiz
   INTEGER, INTENT(IN), DIMENSION(Cnmaps) :: Clegco
   CHARACTER(8), INTENT(IN), DIMENSION(Cnmaps) :: Ccmsid
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     initialize map info data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CMAPDE - map device
   !     CMAPBR - map border
   !     CINTAC - interact flag
   !     CMPNMF - include map name flag
   !     CMPNMC - map name color
   !     CSFCOL - select foreground color
   !     CUFCOL - unselect foreground color
   !     CSBCOL - select background color
   !     CUBCOL - unselect background color
   !     CBACKC - map background color
   !     CMPNMS - map name size
   !     CRLAT  - base map latitude min/max
   !     CRLNG  - base map longitude min/max
   !     CLSIZE - lettering size for commands
   !     CCURMA - current map number
   !     CBASNA - basin name for map title
   !     CLEGFL - legend flag
   !     CBASEY - base position of legend(y)
   !     CBASEX - base position of legend(x)
   !     CLGSIZ - legend text size
   !     CLEGCO - legend text color
   !     CNMAPS - number of maps available
   !     CCMSID - character string id for each map

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   MApdev = Cmapde
   MApbrd = Cmapbr
   INtact = Cintac
   SFcolr = Csfcol
   UFcolr = Cufcol
   SBcolr = Csbcol
   UBcolr = Cubcol
   BAckcl(1) = Cbackc(1)
   BAckcl(2) = Cbackc(2)
   LSize = Clsize
   NMaps = Cnmaps
   CUrmap = Ccurma

   DO i = 1, Cnmaps
      RLat(1, i) = Crlat(1, i)
      RLat(2, i) = Crlat(2, i)
      RLng(1, i) = Crlng(1, i)
      RLng(2, i) = Crlng(2, i)
      BAsnam(i) = Cbasna(i)
      LEgflg(i) = Clegfl(i)
      BAsey(i) = Cbasey(i)
      BAsex(i) = Cbasex(i)
      CMsid(i) = Ccmsid(i)
      MPnmfg(i) = Cmpnmf(i)
      MPnmcl(i) = Cmpnmc(i)
      MPnmsz(i) = Cmpnms(i)
      LGsize(i) = Clgsiz(i)
      LEgcol(i) = Clegco(i)
   END DO

END SUBROUTINE mapini


SUBROUTINE mapget(Pmxmap, Cnmaps, Cmapde, Cmapbr, Cintac, Cmpnmf, Cmpnmc, Csfcol, Cufcol, Csbcol, &
      & Cubcol, Cbackc, Cmpnms, Crlat, Crlng, Clsize, Ccurma, Cbasna, Clegfl, Cbasey, &
      & Cbasex, Clgsiz, Clegco, Ccmsid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Pmxmap
   INTEGER, INTENT(INOUT) :: Cnmaps
   INTEGER, INTENT(OUT) :: Cmapde
   INTEGER, INTENT(OUT) :: Cmapbr
   INTEGER, INTENT(OUT) :: Cintac
   INTEGER, INTENT(OUT), DIMENSION(Pmxmap) :: Cmpnmf
   INTEGER, INTENT(OUT), DIMENSION(Pmxmap) :: Cmpnmc
   INTEGER, INTENT(OUT) :: Csfcol
   INTEGER, INTENT(OUT) :: Cufcol
   INTEGER, INTENT(OUT) :: Csbcol
   INTEGER, INTENT(OUT) :: Cubcol
   INTEGER, INTENT(OUT), DIMENSION(2) :: Cbackc
   REAL, INTENT(OUT), DIMENSION(Pmxmap) :: Cmpnms
   REAL, INTENT(OUT), DIMENSION(2, Pmxmap) :: Crlat
   REAL, INTENT(OUT), DIMENSION(2, Pmxmap) :: Crlng
   REAL, INTENT(OUT) :: Clsize
   INTEGER, INTENT(OUT) :: Ccurma
   CHARACTER(64), INTENT(OUT), DIMENSION(Pmxmap) :: Cbasna
   INTEGER, INTENT(OUT), DIMENSION(Pmxmap) :: Clegfl
   REAL, INTENT(OUT), DIMENSION(Pmxmap) :: Cbasey
   REAL, INTENT(OUT), DIMENSION(Pmxmap) :: Cbasex
   REAL, INTENT(OUT), DIMENSION(Pmxmap) :: Clgsiz
   INTEGER, INTENT(OUT), DIMENSION(Pmxmap) :: Clegco
   CHARACTER(8), INTENT(OUT), DIMENSION(Pmxmap) :: Ccmsid
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map info to write to sta file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     PMXMAP - max number of maps
   !     CMAPDE - map device
   !     CMAPBR - map border
   !     CINTAC - interact flag
   !     CMPNMF - include map name flag
   !     CMPNMC - map name color
   !     CSFCOL - select foreground color
   !     CUFCOL - unselect foreground color
   !     CSBCOL - select background color
   !     CUBCOL - unselect background color
   !     CBACKC - map background color
   !     CMPNMS - map name size
   !     CRLAT  - base map latitude min/max
   !     CRLNG  - base map longitude min/max
   !     CLSIZE - lettering size for commands
   !     CCURMA - current map number
   !     CBASNA - basin name for map title
   !     CLEGFL - legend flag
   !     CBASEY - base position of legend(y)
   !     CBASEX - base position of legend(x)
   !     CLGSIZ - legend text size
   !     CLEGCO - legend text color
   !     CNMAPS - number of maps available
   !     CCMSID - character string identifier for this map

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Cmapde = MApdev
   Cmapbr = MApbrd
   Cintac = INtact
   Csfcol = SFcolr
   Cufcol = UFcolr
   Csbcol = SBcolr
   Cubcol = UBcolr
   Cbackc(1) = BAckcl(1)
   Cbackc(2) = BAckcl(2)
   Clsize = LSize
   Cnmaps = NMaps
   Ccurma = CUrmap

   DO i = 1, Cnmaps
      Crlat(1, i) = RLat(1, i)
      Crlat(2, i) = RLat(2, i)
      Crlng(1, i) = RLng(1, i)
      Crlng(2, i) = RLng(2, i)
      Cbasna(i) = BAsnam(i)
      Clegfl(i) = LEgflg(i)
      Cbasey(i) = BAsey(i)
      Cbasex(i) = BAsex(i)
      Cmpnmf(i) = MPnmfg(i)
      Cmpnmc(i) = MPnmcl(i)
      Cmpnms(i) = MPnmsz(i)
      Clgsiz(i) = LGsize(i)
      Clegco(i) = LEgcol(i)
      Ccmsid(i) = CMsid(i)
   END DO

END SUBROUTINE mapget


SUBROUTINE mapput(Imap, Cmpnmf, Cmpnmc, Cmpnms, Crlat1, Crlat2, Crlng1, Crlng2, Cbasna, Clegfl, &
      & Cbasey, Cbasex, Clgsiz, Clegco, Ccmsid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   INTEGER, INTENT(IN) :: Cmpnmf
   INTEGER, INTENT(IN) :: Cmpnmc
   REAL, INTENT(IN) :: Cmpnms
   REAL, INTENT(IN) :: Crlat1
   REAL, INTENT(IN) :: Crlat2
   REAL, INTENT(IN) :: Crlng1
   REAL, INTENT(IN) :: Crlng2
   CHARACTER(64), INTENT(IN) :: Cbasna
   INTEGER, INTENT(IN) :: Clegfl
   REAL, INTENT(IN) :: Cbasey
   REAL, INTENT(IN) :: Cbasex
   REAL, INTENT(IN) :: Clgsiz
   INTEGER, INTENT(IN) :: Clegco
   CHARACTER(8), INTENT(IN) :: Ccmsid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put a map info data structure to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CMPNMF - include map name flag
   !     CMPNMC - map name color
   !     CMPNMS - map name size
   !     CRLAT  - base map latitude min/max
   !     CRLNG  - base map longitude min/max
   !     CBASNA - basin name for map title
   !     CLEGFL - legend flag
   !     CBASEY - base position of legend(y)
   !     CBASEX - base position of legend(x)
   !     CLGSIZ - legend text size
   !     CLEGCO - legend text color
   !     CCMSID - character string id for each map

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   RLat(1, Imap) = Crlat1
   RLat(2, Imap) = Crlat2
   RLng(1, Imap) = Crlng1
   RLng(2, Imap) = Crlng2
   BAsnam(Imap) = Cbasna
   LEgflg(Imap) = Clegfl
   BAsey(Imap) = Cbasey
   BAsex(Imap) = Cbasex
   CMsid(Imap) = Ccmsid
   MPnmfg(Imap) = Cmpnmf
   MPnmcl(Imap) = Cmpnmc
   MPnmsz(Imap) = Cmpnms
   LGsize(Imap) = Clgsiz
   LEgcol(Imap) = Clegco

END SUBROUTINE mapput


SUBROUTINE mapcur(Ccurma)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ccurma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get current map number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CCURMA - current map number

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ccurma = CUrmap

END SUBROUTINE mapcur


SUBROUTINE curput(Ccurma)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ccurma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put current map number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CCURMA - current map number

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CUrmap = Ccurma

END SUBROUTINE curput


SUBROUTINE mbrget(Cmapbr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Cmapbr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map boundary flag from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CMAPBR - map border

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Cmapbr = MApbrd

END SUBROUTINE mbrget


SUBROUTINE mllget(Imap, Crlat, Crlng)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   REAL, INTENT(OUT), DIMENSION(2) :: Crlat
   REAL, INTENT(OUT), DIMENSION(2) :: Crlng
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map boundary min/max from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     IMAP  - which map to get info about
   !     CRLAT - map boundary lat min/max
   !     CRLNG - map boundary lng min/max

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Crlat(1) = RLat(1, Imap)
   Crlat(2) = RLat(2, Imap)
   Crlng(1) = RLng(1, Imap)
   Crlng(2) = RLng(2, Imap)

END SUBROUTINE mllget


SUBROUTINE mllput(Imap, Crlat, Crlng)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   REAL, INTENT(IN), DIMENSION(2) :: Crlat
   REAL, INTENT(IN), DIMENSION(2) :: Crlng
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put map boundary min/max to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     IMAP  - which map to put info for
   !     CRLAT - map boundary lat min/max
   !     CRLNG - map boundary lng min/max

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   RLat(1, Imap) = Crlat(1)
   RLat(2, Imap) = Crlat(2)
   RLng(1, Imap) = Crlng(1)
   RLng(2, Imap) = Crlng(2)

END SUBROUTINE mllput


SUBROUTINE mdvget(Cmapde)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Cmapde
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map device from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CMAPDE - map device

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Cmapde = MApdev

END SUBROUTINE mdvget


SUBROUTINE mdvput(Cmapde)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cmapde
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put map device to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CMAPDE - map device

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   MApdev = Cmapde

END SUBROUTINE mdvput


SUBROUTINE minget(Cintac)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Cintac
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map device from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CINTAC - map interact flag

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Cintac = INtact

END SUBROUTINE minget


SUBROUTINE mnmget(Imap, Cmpnmf, Cbasna, Cmpnmc, Cmpnms)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   INTEGER, INTENT(OUT) :: Cmpnmf
   CHARACTER(64), INTENT(OUT) :: Cbasna
   INTEGER, INTENT(OUT) :: Cmpnmc
   REAL, INTENT(OUT) :: Cmpnms
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map title info from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     IMAP   - which map to get info about
   !     CMPNMF - map name flag
   !     CMPNMC - map name color
   !     CMPNMS - map name size
   !     CBASNA - map name for title

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Cmpnmf = MPnmfg(Imap)
   Cmpnmc = MPnmcl(Imap)
   Cmpnms = MPnmsz(Imap)
   Cbasna = BAsnam(Imap)

END SUBROUTINE mnmget


SUBROUTINE mnmput(Imap, Cmpnmf, Cbasna, Cmpnmc, Cmpnms)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   INTEGER, INTENT(IN) :: Cmpnmf
   CHARACTER(64), INTENT(IN) :: Cbasna
   INTEGER, INTENT(IN) :: Cmpnmc
   REAL, INTENT(IN) :: Cmpnms
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put map title info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     IMAP   - which map to put info for
   !     CMPNMF - map name flag
   !     CMPNMC - map name color
   !     CMPNMS - map name size
   !     CBASNA - map name for title

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   MPnmfg(Imap) = Cmpnmf
   MPnmcl(Imap) = Cmpnmc
   MPnmsz(Imap) = Cmpnms
   BAsnam(Imap) = Cbasna

END SUBROUTINE mnmput


SUBROUTINE mbkget(Cbackc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(2) :: Cbackc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map background fill colors from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CBACKC - map background fill layer and color

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Cbackc(1) = BAckcl(1)
   Cbackc(2) = BAckcl(2)

END SUBROUTINE mbkget


SUBROUTINE mbkput(Cbackc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(2) :: Cbackc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put map background fill colors to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CBACKC - map background fill layer and color

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   BAckcl(1) = Cbackc(1)
   BAckcl(2) = Cbackc(2)

END SUBROUTINE mbkput


SUBROUTINE mopget(Clsize, Csbcol, Cubcol, Csfcol, Cufcol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Clsize
   INTEGER, INTENT(OUT) :: Csbcol
   INTEGER, INTENT(OUT) :: Cubcol
   INTEGER, INTENT(OUT) :: Csfcol
   INTEGER, INTENT(OUT) :: Cufcol
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map background fill colors from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLSIZE - lettering size for commands
   !     CSFCOL - select foreground color
   !     CUFCOL - unselect foreground color
   !     CSBCOL - select background color
   !     CUBCOL - unselect background color

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Clsize = LSize
   Csfcol = SFcolr
   Cufcol = UFcolr
   Csbcol = SBcolr
   Cubcol = UBcolr

END SUBROUTINE mopget


SUBROUTINE mopput(Clsize, Csbcol, Cubcol, Csfcol, Cufcol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Clsize
   INTEGER, INTENT(IN) :: Csbcol
   INTEGER, INTENT(IN) :: Cubcol
   INTEGER, INTENT(IN) :: Csfcol
   INTEGER, INTENT(IN) :: Cufcol
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put map background fill colors to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLSIZE - lettering size for commands
   !     CSFCOL - select foreground color
   !     CUFCOL - unselect foreground color
   !     CSBCOL - select background color
   !     CUBCOL - unselect background color

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   LSize = Clsize
   SFcolr = Csfcol
   UFcolr = Cufcol
   SBcolr = Csbcol
   UBcolr = Cubcol

END SUBROUTINE mopput


SUBROUTINE mlgget(Imap, Clegfl, Cbasey, Cbasex, Clgsiz, Cicol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   INTEGER, INTENT(OUT) :: Clegfl
   REAL, INTENT(OUT) :: Cbasey
   REAL, INTENT(OUT) :: Cbasex
   REAL, INTENT(OUT) :: Clgsiz
   INTEGER, INTENT(OUT) :: Cicol
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map legend details from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     IMAP   - which map to get info about
   !     CLEGFL - legend flag
   !     CBASEY - base position of legend(y)
   !     CBASEX - base position of legend(x)
   !     CLGSIZ - legend text size
   !     CICOL  - legend text color

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Clgsiz = LGsize(Imap)
   Cicol = LEgcol(Imap)
   Clegfl = LEgflg(Imap)
   Cbasey = BAsey(Imap)
   Cbasex = BAsex(Imap)

END SUBROUTINE mlgget


SUBROUTINE mlgput(Imap, Clegfl, Cbasey, Cbasex, Clgsiz, Cicol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imap
   INTEGER, INTENT(IN) :: Clegfl
   REAL, INTENT(IN) :: Cbasey
   REAL, INTENT(IN) :: Cbasex
   REAL, INTENT(IN) :: Clgsiz
   INTEGER, INTENT(IN) :: Cicol
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put map legend details to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     IMAP   - which map to put info for
   !     CLEGFL - legend flag
   !     CBASEY - base position of legend(y)
   !     CBASEX - base position of legend(x)
   !     CLGSIZ - legend text size
   !     CICOL  - legend text color

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   LGsize(Imap) = Clgsiz
   LEgcol(Imap) = Cicol
   LEgflg(Imap) = Clegfl
   BAsey(Imap) = Cbasey
   BAsex(Imap) = Cbasex

END SUBROUTINE mlgput


SUBROUTINE mapadd(Mapbid, Copzom, Mapid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mapbid
   INTEGER, INTENT(IN) :: Copzom
   INTEGER, INTENT(INOUT) :: Mapid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a new map set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MAPBID - map set base id - default values for new map set
   !     MAPID  - identifier of new map set
   !     COPZOM - copy or zoom flag for new map set

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Mapid = NMaps + 1
   IF (Mapid <= MXMAP) THEN
      !       room for a new map set
      IF (Mapbid > 0 .AND. Mapbid <= NMaps) THEN
         !         use base for map set defaults
         RLat(1, Mapid) = RLat(1, Mapbid)
         RLat(2, Mapid) = RLat(2, Mapbid)
         RLng(1, Mapid) = RLng(1, Mapbid)
         RLng(2, Mapid) = RLng(2, Mapbid)
         BAsnam(Mapid) = BAsnam(Mapbid)
         LEgflg(Mapid) = LEgflg(Mapbid)
         BAsey(Mapid) = BAsey(Mapbid)
         BAsex(Mapid) = BAsex(Mapbid)
         MPnmfg(Mapid) = MPnmfg(Mapbid)
         MPnmcl(Mapid) = MPnmcl(Mapbid)
         MPnmsz(Mapid) = MPnmsz(Mapbid)
         LGsize(Mapid) = LGsize(Mapbid)
         LEgcol(Mapid) = LEgcol(Mapbid)
         IF (Copzom == 1) THEN
            !           copying this map set
            CMsid(Mapid) = "<COPY>"
         ELSE
            !           zoomed to get this map set
            CMsid(Mapid) = "<ZOOM>"
         END IF
      ELSE
         !         general defaults
         RLat(1, Mapid) = 0.0
         RLat(2, Mapid) = 0.0
         RLng(1, Mapid) = 0.0
         RLng(2, Mapid) = 0.0
         BAsnam(Mapid) = " "
         LEgflg(Mapid) = 0
         BAsey(Mapid) = 0.0
         BAsex(Mapid) = 0.0
         MPnmfg(Mapid) = 0
         MPnmcl(Mapid) = 0
         MPnmsz(Mapid) = 0.0
         LGsize(Mapid) = 0.0
         LEgcol(Mapid) = 0
         IF (Copzom == 1) THEN
            !           copying this map set
            CMsid(Mapid) = "<COPY>"
         ELSE
            !           zoomed to get this map set
            CMsid(Mapid) = "<ZOOM>"
         END IF
      END IF
      !       update number of classes
      NMaps = Mapid
   ELSE
      !       no room
      Mapid = 0
   END IF

END SUBROUTINE mapadd


SUBROUTINE mapdel(Mapdid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mapdid
   !
   ! Local variable declarations
   !
   INTEGER :: id
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a set of map specs

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MAPDID - map set id to delete

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Mapdid > 0 .AND. Mapdid <= NMaps) THEN
      !       the map set exists to delete
      IF (Mapdid < NMaps) THEN
         !         move later map sets
         DO id = Mapdid, NMaps - 1
            RLat(1, id) = RLat(1, id + 1)
            RLat(2, id) = RLat(2, id + 1)
            RLng(1, id) = RLng(1, id + 1)
            RLng(2, id) = RLng(2, id + 1)
            BAsnam(id) = BAsnam(id + 1)
            LEgflg(id) = LEgflg(id + 1)
            BAsey(id) = BAsey(id + 1)
            BAsex(id) = BAsex(id + 1)
            MPnmfg(id) = MPnmfg(id + 1)
            MPnmcl(id) = MPnmcl(id + 1)
            MPnmsz(id) = MPnmsz(id + 1)
            LGsize(id) = LGsize(id + 1)
            LEgcol(id) = LEgcol(id + 1)
            CMsid(id) = CMsid(id + 1)
         END DO
      END IF
      !       update number of map sets
      NMaps = NMaps - 1
   END IF

END SUBROUTINE mapdel


SUBROUTINE cllabx(Rlat, Rlng, Axmin, Axmax, Aymin, Aymax)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(2) :: Rlat
   REAL, INTENT(IN), DIMENSION(2) :: Rlng
   REAL, INTENT(INOUT) :: Axmin
   REAL, INTENT(INOUT) :: Axmax
   REAL, INTENT(INOUT) :: Aymin
   REAL, INTENT(INOUT) :: Aymax
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: albx, alby, dlat, dlng
   EXTERNAL cllal1
   !
   ! End of declarations
   !

   !     calcs albers box which includes all of a lat-lng box

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RLAT  - min and max latitude
   !     RLNG  - min and max longitude
   !     AXMIN - albers x min
   !     AXMAX - albers x max
   !     AYMIN - albers y min
   !     AYMAX - albers y max

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   dlat = Rlat(1)
   dlng = -Rlng(1)
   CALL cllal1(dlat, dlng, albx, alby)
   Axmin = albx
   Axmax = albx
   Aymin = alby
   Aymax = alby
   !     mn,mx
   dlng = -Rlng(2)
   CALL cllal1(dlat, dlng, albx, alby)
   IF (albx < Axmin) Axmin = albx
   IF (albx > Axmax) Axmax = albx
   IF (alby < Aymin) Aymin = alby
   IF (alby > Aymax) Aymax = alby
   !     mx,mx
   dlat = Rlat(2)
   CALL cllal1(dlat, dlng, albx, alby)
   IF (albx < Axmin) Axmin = albx
   IF (albx > Axmax) Axmax = albx
   IF (alby < Aymin) Aymin = alby
   IF (alby > Aymax) Aymax = alby
   !     mx,mn
   dlng = -Rlng(1)
   CALL cllal1(dlat, dlng, albx, alby)
   IF (albx < Axmin) Axmin = albx
   IF (albx > Axmax) Axmax = albx
   IF (alby < Aymin) Aymin = alby
   IF (alby > Aymax) Aymax = alby

END SUBROUTINE cllabx


SUBROUTINE cllal1(Dlat, Dlon, X, Y)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAPRM.INC'
   !
   ! Dummy argument declarations
   !
   REAL(KIND=REAL64), INTENT(IN) :: Dlat
   REAL(KIND=REAL64), INTENT(IN) :: Dlon
   REAL(KIND=REAL64), INTENT(OUT) :: X
   REAL(KIND=REAL64), INTENT(OUT) :: Y
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), SAVE :: bd, degrad, fr2b, rho0, rho1sq, spsi1
   REAL(KIND=REAL64) :: dif, rho
   !
   ! End of declarations
   !

   !     Converts latitude and longitude (degrees) to the Albers
   !        equal area projection for the United States.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DLAT   - Latitude in degrees.
   !     DLON   - Longitude in degrees.
   !     X      - X Albers coordinates
   !     Y      - Y Albers coordinates

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALZATIONS + + +
   DATA rho1sq/8.4607444756165D13/
   DATA fr2b/1.3466195843067D14/
   DATA spsi1/0.4924235601035D00/
   !     DATA RHO0   /9914713.649668/
   DATA rho0/9909400.0/
   DATA bd/1.0521490583632D-02/
   DATA degrad/1.7453292519943E-02/
   !     noew comes from calling program thru common
   !     DATA LAM0   /-119.0/

   !     + + + END SPECIFICATIONS + + +

   rho = dsqrt(rho1sq + fr2b * (spsi1 - dsin(degrad * Dlat)))
   dif = bd * (Dlon - LAm0)
   X = rho * dsin(dif)
   Y = rho0 - rho * dcos(dif)

END SUBROUTINE cllal1


SUBROUTINE caldis(X1, Y1, Hancnt, Hanx, Hany, Handis, Hanclo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Hancnt
   REAL, INTENT(IN) :: X1
   REAL, INTENT(IN) :: Y1
   REAL, INTENT(IN), DIMENSION(Hancnt) :: Hanx
   REAL, INTENT(IN), DIMENSION(Hancnt) :: Hany
   REAL, INTENT(INOUT), DIMENSION(Hancnt) :: Handis
   INTEGER, INTENT(OUT) :: Hanclo
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL :: mdis, xdis, ydis
   !
   ! End of declarations
   !

   !     calculates distances between point and handles

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     X1     - x coordinate to calculate distances from
   !     Y1     - y coordinate to calculate distances from
   !     HANCNT - count of handles
   !     HANX   - array of handle x coordinates
   !     HANY   - array of handle y coordinates
   !     HANDIS - array of distances to each handle point
   !     HANCLO - index of closest point

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   mdis = 1.0E30
   Hanclo = 0

   DO i = 1, Hancnt
      xdis = X1 - Hanx(i)
      ydis = Y1 - Hany(i)
      Handis(i) = sqrt((xdis * xdis) + (ydis * ydis))
      IF (Handis(i) < mdis) THEN
         !         closest so far
         Hanclo = i
         mdis = Handis(i)
      END IF
   END DO

END SUBROUTINE caldis


SUBROUTINE calll1(X, Y, Dlat, Dlon)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAPRM.INC'
   !
   ! Dummy argument declarations
   !
   REAL(KIND=REAL64), INTENT(IN) :: X
   REAL(KIND=REAL64), INTENT(IN) :: Y
   REAL(KIND=REAL64), INTENT(OUT) :: Dlat
   REAL(KIND=REAL64), INTENT(OUT) :: Dlon
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: a, b, p, phi, phi0, q, q0, q1, q2, rphi, slp1, sup1, t, temp, temp0, temp1,&
         & temp11, temp2, temp22, theta, xm1, xm2
   REAL(KIND=REAL64), SAVE :: aa, c, clon, e2, eccen, p0, xn
   INTEGER :: i
   INTEGER, SAVE :: init
   REAL :: olat, olon, slp, sup
   REAL(KIND=REAL64), SAVE :: radian
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform from X/Y Albers conic equal-area projection to Long/Lat

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     X      - X Albers coordinates
   !     Y      - Y Albers coordinates
   !     DLAT   - Latitude in degrees.
   !     DLON   - Longitude in degrees.

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA init/0/
   DATA radian/57.2957795D0/

   !     + + + END SPECIFICATIONS + + +

   IF (init == 0) THEN
      !       compute transformation constatns
      olat = 23.0
      olon = LAm0
      a = 6378206.4
      b = 6356583.8
      slp = 29.5
      sup = 45.5
      phi0 = olat / radian
      slp1 = slp / radian
      sup1 = sup / radian
      e2 = (a * a - b * b) / (a * a)
      eccen = dsqrt(e2)
      temp0 = 1.0D0 - e2 * dsin(phi0) * dsin(phi0)
      temp1 = 1.0D0 - e2 * dsin(slp1) * dsin(slp1)
      temp11 = dsqrt(temp1)
      temp2 = 1.0D0 - e2 * dsin(sup1) * dsin(sup1)
      temp22 = dsqrt(temp2)
      xm1 = dcos(slp1) / temp11
      xm2 = dcos(sup1) / temp22
      q1 = dlog((1.0D0 - eccen * dsin(slp1)) / (1.0D0 + eccen * dsin(slp1)))
      q1 = q1 * (1.0D0 / (2.0D0 * eccen))
      q1 = (dsin(slp1) / temp1) - q1
      q1 = (1.0D0 - e2) * q1
      q2 = dlog((1.0D0 - eccen * dsin(sup1)) / (1.0D0 + eccen * dsin(sup1)))
      q2 = q2 * (1.0D0 / (2.0D0 * eccen))
      q2 = (dsin(sup1) / temp2) - q2
      q2 = (1.0D0 - e2) * q2
      q0 = dlog((1.0D0 - eccen * dsin(phi0)) / (1.0D0 + eccen * dsin(phi0)))
      q0 = q0 * (1.0D0 / (2.0D0 * eccen))
      q0 = (dsin(phi0) / temp0) - q0
      q0 = (1.0D0 - e2) * q0
      xn = (xm1 * xm1 - xm2 * xm2) / (q2 - q1)
      c = xm1 * xm1 + xn * q1
      p0 = a * (dsqrt(c - xn * q0)) / xn
      clon = olon
      aa = a
      init = 1
   END IF

   !     do transformation
   p = dsqrt(X * X + (p0 - Y) * (p0 - Y))
   theta = datan(X / (p0 - Y))
   theta = theta * radian
   q = (c - (p * xn / aa) * (p * xn / aa)) / xn
   t = q / (1.0D0 - e2)
   phi = dasin(q / 2.0D0) * radian
   i = 0
   Loop_1_1: DO
      i = i + 1
      rphi = phi / radian
      temp = (1.0D0 - e2 * dsin(rphi) * dsin(rphi))
      temp1 = t - (dsin(rphi) / temp)
      temp2 = dlog((1.0D0 - eccen * dsin(rphi)) / (1.0D0 + eccen * dsin(rphi)))
      temp2 = temp2 * (1.0D0 / (2.0D0 * eccen))
      temp1 = temp1 + temp2
      temp1 = temp1 * radian
      temp1 = temp1 * (temp * temp) / (2.0D0 * dcos(rphi))
      phi = phi + temp1
      IF (dabs(temp1) <= 0.0000001D0 .OR. i >= 100) THEN

         Dlat = phi
         Dlon = clon + (theta / xn)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE calll1
