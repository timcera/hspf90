!

SUBROUTINE ucggen(Ooutle, Oresmf, Orunfg, Ospout, Ounit, Osdati, Oedati, Orninf, Owdmfl, Oscen, &
      & Owname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ooutle
   INTEGER, INTENT(OUT) :: Oresmf
   INTEGER, INTENT(OUT) :: Orunfg
   INTEGER, INTENT(OUT) :: Ospout
   INTEGER, INTENT(OUT) :: Ounit
   INTEGER, INTENT(OUT), DIMENSION(5) :: Osdati
   INTEGER, INTENT(OUT), DIMENSION(5) :: Oedati
   CHARACTER(80), INTENT(OUT) :: Orninf
   INTEGER, INTENT(OUT) :: Owdmfl
   CHARACTER(8), INTENT(OUT) :: Oscen
   CHARACTER(64), INTENT(OUT) :: Owname
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get general info from common for making a uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OOUTLE - hspf output level
   !     ORESMF - resume flag
   !     ORUNFG - run flag
   !     OSPOUT - special actions output level
   !     OUNIT  - unit system
   !     OSDATI - start date
   !     OEDATI - end date
   !     ORNINF - run info
   !     OWDMFL - wdm file unit number
   !     OSCEN  - new scenario name
   !     OWNAME - wdm file name

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Ooutle = OUtlev
   Oresmf = REsmfg
   Orunfg = RUnfg
   Ospout = SPout
   DO i = 1, 5
      Osdati(i) = SDatim(i)
      Oedati(i) = EDatim(i)
   END DO
   Ounit = UNit
   Orninf = RNinfo
   Owdmfl = WDmsfl
   Oscen = CScen
   Owname = WDmnam

END SUBROUTINE ucggen


SUBROUTINE ucgnex(Onumex)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Onumex
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of external source flow records from common
   !     * default values filled in GISREA *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONUMEX - number of external source flows

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Onumex = NUmext

END SUBROUTINE ucgnex


SUBROUTINE ucgext(Inumex, Oextsr, Oraext, Ocexts)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inumex
   INTEGER, INTENT(OUT), DIMENSION(Inumex, 2) :: Oextsr
   REAL, INTENT(OUT), DIMENSION(Inumex) :: Oraext
   CHARACTER(8), INTENT(OUT), DIMENSION(Inumex) :: Ocexts
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get external source flow info from common
   !     * default values filled in GISREA *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INUMEX - number of external source flows
   !     OEXTSR - array of data set number and reach it connects to
   !     ORAEXT - array of areas of each external source
   !     OCEXTS - array of names of exernal source locations

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, NUmext
      Oextsr(i, 1) = EXtsrc(i, 1)
      Oextsr(i, 2) = EXtsrc(i, 2)
      Ocexts(i) = CExtsr(i)
      Oraext(i) = RAext(i)
   END DO

END SUBROUTINE ucgext


SUBROUTINE ucgnli(Ondsni)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ondsni
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of local inflow candidates to common
   !     * default values can be filled using UCIDSN *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONDSNI - number of local inflow data set candidates

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ondsni = NDsnin

END SUBROUTINE ucgnli


SUBROUTINE ucglin(Indsni, Odsnin, Oareai)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Indsni
   INTEGER, INTENT(OUT), DIMENSION(Indsni) :: Odsnin
   REAL, INTENT(OUT), DIMENSION(Indsni) :: Oareai
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get local inflow candidate info from common
   !     * default values can be filled using UCIDSN *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDSNI - number of local inflow data set candidates
   !     ODSNIN - array of data set number for each local inflow candidates
   !     OAREAI - array of areas of each local inflow candidate

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, NDsnin
      Odsnin(i) = DSnin(i)
      Oareai(i) = AReain(i)
   END DO

END SUBROUTINE ucglin


SUBROUTINE ucgout(Inr, Oout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inr
   INTEGER, INTENT(OUT), DIMENSION(Inr) :: Oout
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put output site info to common
   !     * default values can be filled using UCIDSN *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INR    - number of reaches
   !     OOUT   - flag indicating if output is desired here (-999 no, otherwise
   !              base data set for numbering output data sets)

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Inr
      Oout(i) = OUtsit(i)
   END DO

END SUBROUTINE ucgout


SUBROUTINE ucgnrc(Onr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Onr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of reaches from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONR    - number of reaches

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Onr = NReach

END SUBROUTINE ucgnrc


SUBROUTINE ucgrch(Inr, Ocrch, Orchme, Olen, Odelth, Oupele, Odnele, Ouplat, Ouplon, Odnlat, &
      & Odnlon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inr
   CHARACTER(12), INTENT(OUT), DIMENSION(Inr) :: Ocrch
   INTEGER, INTENT(OUT), DIMENSION(Inr) :: Orchme
   REAL, INTENT(OUT), DIMENSION(Inr) :: Olen
   REAL, INTENT(OUT), DIMENSION(Inr) :: Odelth
   REAL, INTENT(OUT), DIMENSION(Inr) :: Oupele
   REAL, INTENT(OUT), DIMENSION(Inr) :: Odnele
   REAL, INTENT(OUT), DIMENSION(Inr) :: Ouplat
   REAL, INTENT(OUT), DIMENSION(Inr) :: Ouplon
   REAL, INTENT(OUT), DIMENSION(Inr) :: Odnlat
   REAL, INTENT(OUT), DIMENSION(Inr) :: Odnlon
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get reach table info from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INR    - number of reaches
   !     OCRCH  - reach name
   !     ORCHME - array of met segments assoc with each reach
   !     OLEN   - (hspf parm) length of each reach
   !     ODELTH - (hspf parm) diff in elevation for each reach
   !     OUPELE - elevation at upstream end of each reach
   !     ODNELE - elevation at downstream end of each reach
   !     OUPLAT - latitude of upstream end of each reach
   !     OUPLON - longitude of upstream end of each reach
   !     ODNLAT - latitude of downstream end of each reach
   !     ODNLON - longitude of downstream end of each reach

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, NReach
      Ocrch(i) = CRch(i)
      Orchme(i) = RChmet(i)
      Olen(i) = LEn(i)
      Odelth(i) = DElth(i)
      Oupele(i) = UPelev(i)
      Odnele(i) = DNelev(i)
      Ouplat(i) = UPlat(i)
      Ouplon(i) = UPlon(i)
      Odnlat(i) = DNlat(i)
      Odnlon(i) = DNlon(i)
   END DO

END SUBROUTINE ucgrch


SUBROUTINE ucgirc(Ir, Ocrch)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ir
   CHARACTER(12), INTENT(OUT) :: Ocrch
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get name of this reach

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IR     - reach number
   !     OCRCH  - reach name

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ocrch = CRch(Ir)

END SUBROUTINE ucgirc


SUBROUTINE ucgnco(Onrc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Onrc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of reach connections from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONRC   - number of reach to reach connections

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Onrc = NRconn

END SUBROUTINE ucgnco


SUBROUTINE ucgcon(Inrc, Or2r)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inrc
   INTEGER, INTENT(OUT), DIMENSION(Inrc, 2) :: Or2r
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put reach connection table info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INRC   - number of reach to reach connections
   !     OR2R   - array of reach to reach source/target pairs

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, NRconn
      Or2r(i, 1) = R2rcon(i, 1)
      Or2r(i, 2) = R2rcon(i, 2)
   END DO

END SUBROUTINE ucgcon


SUBROUTINE ucgnla(Onlu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Onlu
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of land uses from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONLU   - number of land uses

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Onlu = NLandu

END SUBROUTINE ucgnla


SUBROUTINE ucglan(Inlu, Ocland, Olandp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inlu
   CHARACTER(12), INTENT(OUT), DIMENSION(Inlu) :: Ocland
   INTEGER, INTENT(OUT), DIMENSION(Inlu) :: Olandp
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get land use table info from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INLU   - number of land uses
   !     OCLAND - array of land use names
   !     OLANDP - array of type of each land use 1-perv, 2-imperv

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, NLandu
      Ocland(i) = CLand(i)
      Olandp(i) = LAndpi(i)
   END DO

END SUBROUTINE ucglan


SUBROUTINE ucgare(Inlu, Inr, Oarea)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inlu
   INTEGER, INTENT(IN) :: Inr
   REAL, INTENT(OUT), DIMENSION(Inlu, Inr) :: Oarea
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get area table info from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INLU   - number of land uses
   !     INR    - number of reaches
   !     OAREA  - array of areas of each land use contributing to each reach

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO j = 1, Inr
      DO i = 1, Inlu
         Oarea(i, j) = ARealr(i, j)
      END DO
   END DO

END SUBROUTINE ucgare


SUBROUTINE ucgnme(Onmet, Onevap)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Onmet
   INTEGER, INTENT(OUT) :: Onevap
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of met stations and evap stations from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONMET  - number of met segments
   !     ONEVAP - number of evap data sets

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Onmet = NMetsg
   Onevap = NEvap

END SUBROUTINE ucgnme


SUBROUTINE ucgmet(Inmet, Inevap, Ope, Ocmets)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inmet
   INTEGER, INTENT(IN) :: Inevap
   INTEGER, INTENT(OUT), DIMENSION(Inmet + Inevap) :: Ope
   CHARACTER(8), INTENT(OUT), DIMENSION(Inmet + Inevap) :: Ocmets
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get met table info from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INMET  - number of met segments
   !     INEVAP - number of evap data sets
   !     OPE    - array of flags indicating if this is a precip or evap segment
   !     OCMETS - array of met station names

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Inmet + Inevap
      Ope(i) = PRcevp(i)
      Ocmets(i) = CMets(i)
   END DO

END SUBROUTINE ucgmet


SUBROUTINE ucgnra(Onrat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Onrat
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of rating curves from common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ONRAT  - number of rating curves

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Onrat = NUmrat

END SUBROUTINE ucgnra


SUBROUTINE ucgrat(Imxrow, Inrat, Onumr, Oarea, Orat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imxrow
   INTEGER, INTENT(IN) :: Inrat
   INTEGER, INTENT(OUT), DIMENSION(Inrat) :: Onumr
   REAL, INTENT(OUT), DIMENSION(Inrat) :: Oarea
   REAL, INTENT(OUT), DIMENSION(Inrat, Imxrow, 4) :: Orat
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get rating curve info from common block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IMXROW - max number of rows in a rating curve
   !     INRAT  - number of rating curves
   !     ONUMR  - number of rows in each rating curve
   !     OAREA  - area associated with each rating curve
   !     ORAT   - rating curve data

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, NUmrat
      Onumr(i) = NUmrow(i)
      Oarea(i) = ARea(i)
      DO j = 1, NUmrow(i)
         DO k = 1, 4
            Orat(i, j, k) = RAt(i, j, k)
         END DO
      END DO
   END DO

END SUBROUTINE ucgrat
