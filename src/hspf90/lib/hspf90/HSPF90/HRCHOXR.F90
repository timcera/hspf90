SUBROUTINE poxrx
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_crhox, ONLY: &
         benrfg, &
         bod, &
         cforea, &
         cfpres, &
         delt60, &
         delth, &
         dopfg, &
         dox, &
         elev, &
         gqalfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         kbod20, &
         kodset, &
         len, &
         lkfg, &
         messu, &
         oxcf3, &
         oxcf4, &
         oxpm1, &
         oxpm2, &
         oxpm3, &
         oxpm4, &
         oxwcnt, &
         rbod, &
         rdox, &
         reakt, &
         reamfg, &
         satdo, &
         tcginv, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for the oxrx section of rchres application module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i4
   INTEGER, DIMENSION(2) :: ival
   REAL, DIMENSION(3) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION OXRX")
   END IF

   i1 = 1

   OXwcnt = 0

   IF (GQfg <= 0 .OR. GQalfg(4)/=1) THEN
      !       reaeration data have already been processed
      !       flags - table-type ox-flags
      i2 = 71
      i4 = 2
      CALL itable(i2, i1, i4, UUnits, ival)

      OXpm1 = ival(1)
      DOpfg = ival(2)

      IF (HTfg == 0) THEN
         !         get elevation and compute pressure correction factor -
         !         table-type elev
         i2 = 73
         i4 = 1
         CALL rtable(i2, i1, i4, UUnits, rval(1))
         ELev = rval(1)
         CFpres = ((288.0 - 0.001981 * ELev) / 288.0)**5.256

      END IF

      IF (LKfg == 1) THEN
         !         rchres is a lake - get reaeration parameter from table-type
         !         ox-cforea
         i2 = 75
         i4 = 1
         CALL rtable(i2, i1, i4, UUnits, rval(1))
         CForea = rval(1)

      ELSE
         !         rchres is a free-flowing stream
         !         casentry reamfg
         SELECT CASE (REamfg)
         CASE (1)
         CASE (2)

            !         case 2
            !           owen/churchill/o'connor-dobbins - table-type ox-tcginv
            i2 = 78
            i4 = 1
            CALL rtable(i2, i1, i4, UUnits, rval(1))

            TCginv = rval(1)
            GOTO 100
         CASE (3)

            !         case 3
            !           user formula - table-type ox-reaparm
            i2 = 79
            i4 = 4
            CALL rtable(i2, i1, i4, UUnits, OXpm4(1))
            GOTO 100
         END SELECT
         !         case 1
         !           tsivoglou method - table-type ox-tsivoglou
         i2 = 76
         i4 = 2
         CALL rtable(i2, i1, i4, UUnits, rval(1))

         REakt = rval(1)
         TCginv = rval(2)
         IF (HYdrfg == 0) THEN
            !             read in len, delth - table-type ox-len-delth
            i2 = 77
            i4 = 2
            CALL rtable(i2, i1, i4, UUnits, rval(1))

            LEn = rval(1)
            DElth = rval(2)

            !             len, delth are available from hydr

         END IF

         !         endcase

      END IF
   END IF

   100 IF (BEnrfg == 1) THEN
      !       get benthic release parms - table-type ox-benparm
      i2 = 74
      i4 = 6
      CALL rtable(i2, i1, i4, UUnits, OXpm3(1))

      !       convert units from 1/hr to 1/ivl
      OXpm3(1) = OXpm3(1) * DElt60
      OXpm3(4) = OXpm3(4) * DElt60
      OXpm3(5) = OXpm3(5) * DElt60

   END IF

   !     get general parameters - these always required
   !     table-type ox-genparm
   i2 = 72
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, OXpm2(1))

   !     convert units from 1/hr to 1/ivl
   KBod20 = KBod20 * DElt60
   KOdset = KOdset * DElt60

   !     initial concentrations - table-type ox-init
   i2 = 80
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, rval(1))

   DOx = rval(1)
   RDox = REAL(DOx * VOl, KIND=KIND(RDox))
   BOd = rval(2)
   RBod = REAL(BOd * VOl, KIND=KIND(RBod))
   SAtdo = rval(3)

   !     initialize dissolved oxygen & bod fluxes
   DO i = 1, 9
      OXcf3(i, 1) = 0.0
   END DO
   DO i = 1, 8
      OXcf4(i, 1) = 0.0
   END DO

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION OXRX")
   END IF

END SUBROUTINE poxrx


SUBROUTINE oxrx
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhox, ONLY: &
         avdepe, &
         avvele, &
         bendox, &
         benod, &
         benrfg, &
         bnrbod, &
         bod, &
         boddox, &
         bodox, &
         brbod, &
         cforea, &
         cfpres, &
         datim, &
         decbod, &
         delt60, &
         delth, &
         delts, &
         depcor, &
         dopfg, &
         dox, &
         eovol, &
         erovol, &
         expod, &
         expred, &
         exprel, &
         exprev, &
         gatfp, &
         gatmp, &
         gqalfg, &
         gqfg, &
         ibod, &
         idofp, &
         idox, &
         iodfp, &
         ivl1, &
         kbod20, &
         kodset, &
         korea, &
         len, &
         lkfg, &
         messu, &
         msgfl, &
         nexits, &
         obod, &
         odox, &
         oxfg, &
         oxwcnt, &
         prcdox, &
         prec, &
         precfp, &
         rchno, &
         readox, &
         reak, &
         reakt, &
         reamfg, &
         robod, &
         rodox, &
         sarea, &
         satdo, &
         scrfac, &
         snkbod, &
         sovol, &
         srovol, &
         stcor, &
         tcben, &
         tcbod, &
         tcginv, &
         totbod, &
         totdox, &
         tw, &
         uunits, &
         vol, &
         vols, &
         wdfp, &
         wind
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate primary do, bod balances

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: bodbnr, doben, domass, doprec, dorea, satdop, tmpbod, tmpdox, volsp
   REAL(KIND=REAL64) :: dpbod, dpdox
   CHARACTER(6) :: msecnm, opfgnm, tsnam
   INTEGER :: reqfg, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "OXRX  "/

   !  + + + EXTERNALS + + +
   EXTERNAL advect, boddec, hreqts, omsg, omstd, omsti, omstr, oxben, oxrea, sink

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 347

   !     single precision version of vol

   volsp = REAL(VOl, KIND=KIND(volsp))

   !     get inflowing material from pad

   IF (IDofp > 0) THEN
      IDox = PAd(IDofp + IVl1)
   ELSE
      IDox = 0.0
   END IF

   IF (IOdfp > 0) THEN
      IBod = PAd(IOdfp + IVl1)
   ELSE
      IBod = 0.0
   END IF

   IF (OXfg == 2 .AND. AVdepe < STcor) THEN
      !       water level is low and using option, save conc for later
      tmpdox = DOx
      tmpbod = BOd
   END IF

   !     advect dissolved oxygen

   dpdox = DOx
   CALL advect(IDox, VOls, SRovol, VOl, ERovol, SOvol(1), EOvol(1), NExits, dpdox, ROdox, ODox(1))
   DOx = REAL(dpdox, KIND=KIND(DOx))

   !     advect bod

   dpbod = BOd
   CALL advect(IBod, VOls, SRovol, VOl, ERovol, SOvol(1), EOvol(1), NExits, dpbod, RObod, OBod(1))
   BOd = REAL(dpbod, KIND=KIND(BOd))

   !     new code to add DO in precip -- 1/2018 pbd
   PRcdox = 0.0
   IF (DOpfg > 0) THEN

      !       get precipitation time series
      IF (PRecfp >= 1) THEN
         !         precipitation is input
         PRec = PAd(PRecfp + IVl1)
      ELSE
         !         no precipitation
         PRec = 0.0
      END IF

      IF (PRec > 0.0001) THEN
         !         get gage air temperature
         reqfg = 2
         tsnam = "GATMP "
         CALL hreqts(GAtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, GAtfp, GAtmp)

         !         calculate oxygen saturation level for current air
         !         temperature; satdo is expressed as mg oxygen per liter

         satdop = 14.652 + GAtmp * (-0.41022 + GAtmp * (0.007991 - 0.7777E-4 * GAtmp))

         !         adjust satdo to conform to prevalent atmospheric pressure
         !         conditions; cfpres is the ratio of site pressure to sea level
         !         pressure

         satdop = CFpres * satdop

         IF (satdop < 0.0) THEN
            !           warning - this occurs only when air temperature is very
            !           high - above about 66 C.  Usually means error in input gatmp
            CALL omstd(DAtim)
            CALL omsti(RChno)
            CALL omstr(satdop)
            CALL omstr(GAtmp)
            sgrp = 2
            CALL omsg(MEssu, MSgfl, sclu, sgrp, OXwcnt)
            !           reset saturation level
            satdop = 0.0
         END IF

         !         compute DO mass from precipitation
         doprec = PRec * SArea * satdop
         !     PREC = ft (or m)
         !     SAREA = ft2 (or m2)
         !     SATDOP = mg oxygen/l
         !           DOPREC = mg ft3 / l (or mg m3 /l)

         !         compute DO mass already in reach (mg/l * ft3)
         domass = REAL(DOx * VOl, KIND=KIND(domass))
         !           DOMASS = mg ft3 / l (or mg m3 /l)

         !         update dissolved oxygen with precipitation DO flux
         IF (doprec > 0.0001) THEN
            DOx = REAL((domass + doprec) / (VOl), KIND=KIND(DOx))
            IDox = IDox + doprec
            !           for debugging
            !            write(messu,*) 'SATDOP, DOPREC, DOMASS, DOX: ',
            !     1                      SATDOP, DOPREC, DOMASS, DOX
            !            write(messu,*) 'PREC, SAREA, VOL: ',
            !     1                      PREC, SAREA, VOL
         END IF

         !         transfer precipitation DO flux to OXCF3
         PRcdox = doprec
      END IF
   END IF

   !     end of new code to add DO in precip

   IF (AVdepe > 0.17) THEN

      !       sink bod

      CALL sink(VOl, AVdepe, KOdset, dpbod, SNkbod)
      BOd = REAL(dpbod, KIND=KIND(BOd))
      SNkbod = -SNkbod

      IF (BEnrfg == 1) THEN

         !         simulate benthal oxygen demand and benthal release of bod,
         !         and compute associated fluxes

         CALL oxben(BRbod(1), BEnod, TW, DEpcor, SCrfac, TCben, EXpod, EXprel, DOx, BOd, doben, &
               & bodbnr)

         BEndox = -doben * volsp
         BNrbod = bodbnr * volsp

         !         benthal influences are not considered

      END IF

      IF (LKfg == 1) THEN
         !         get wind movement from inpad for calculation of
         !         reaeration
         !BRB      WIND= PAD(WDFP + IVL1)
         reqfg = 4
         tsnam = "WIND  "
         opfgnm = "LKFG  "
         CALL hreqts(WDfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, LKfg, WInd)
      ELSE
         WInd = 0.0
      END IF

      !       calculate oxygen reaeration

      !         korea has already been calculated in section gqual

      IF (GQfg <= 0 .OR. GQalfg(4)/=1) CALL oxrea(LKfg, WInd, CForea, AVvele, AVdepe, TCginv, &
            & REamfg, REak, REakt, EXpred, EXprev, LEn, DElth, TW, DElts, DElt60, UUnits, KOrea)

      !       calculate oxygen saturation level for current water
      !       temperature; satdo is expressed as mg oxygen per liter

      SAtdo = 14.652 + TW * (-0.41022 + TW * (0.007991 - 0.7777E-4 * TW))

      !       adjust satdo to conform to prevalent atmospheric pressure
      !       conditions; cfpres is the ratio of site pressure to sea level
      !       pressure

      SAtdo = CFpres * SAtdo

      IF (SAtdo < 0.0) THEN
         !         warning - this occurs only when water temperature is very
         !         high - above about 66 C.  Usually means error in input
         !         gatmp (or tw if htrch is not being simulated).
         CALL omstd(DAtim)
         CALL omsti(RChno)
         CALL omstr(SAtdo)
         CALL omstr(TW)
         sgrp = 1
         CALL omsg(MEssu, MSgfl, sclu, sgrp, OXwcnt)
         !         reset saturation level
         SAtdo = 0.0
      END IF

      !       compute dissolved oxygen value after reaeration,and
      !       the reaeration flux

      dorea = KOrea * (SAtdo - DOx)
      DOx = DOx + dorea
      REadox = dorea * volsp

      !       calculate bod decay, and compute associated fluxes

      CALL boddec(TW, KBod20, TCbod, BOd, DOx, BOdox)

      BOddox = -BOdox * volsp
      DEcbod = -BOdox * volsp

   ELSE

      !       there is too little water to warrant simulation of
      !       quality processes

      BOdox = 0.0
      REadox = 0.0
      BOddox = 0.0
      BEndox = 0.0
      DEcbod = 0.0
      BNrbod = 0.0
      SNkbod = 0.0

   END IF

   IF (OXfg == 2 .AND. AVdepe < STcor) THEN
      !       water level is low and using option
      !       don't recalc concentration
      DOx = tmpdox
      BOd = tmpbod
   END IF

   TOtdox = REadox + BOddox + BEndox
   TOtbod = DEcbod + BNrbod + SNkbod

END SUBROUTINE oxrx


SUBROUTINE boddec(Tw, Kbod20, Tcbod, Bod, Dox, Bodox)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate bod decay

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Kbod20
   REAL, INTENT(IN) :: Tcbod
   REAL, INTENT(INOUT) :: Bod
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Bodox

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TW     - water temperature in degrees C
   !     KBOD20 - ???
   !     TCBOD  - ???
   !     BOD    - ???
   !     DOX    - dissolved oxygen concentration in mg/l
   !     BODOX  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate concentration of oxygen required to satisfy computed bod
   !     decay; bodox is expressed as mg oxygen/liter.ivl

   Bodox = (Kbod20 * (Tcbod**(Tw - 20.0))) * Bod
   IF (Bodox > Bod) Bodox = Bod

   !     adjust dissolved oxygen state variable to acount for oxygen
   !     lost to bod decay, and compute concentration flux
   IF (Bodox >= Dox) THEN
      Bodox = Dox
      Dox = 0.0
   ELSE
      Dox = Dox - Bodox
   END IF

   !     adjust bod state variable to account for bod decayed
   Bod = Bod - Bodox
   IF (Bod < 0.0001) Bod = 0.0

END SUBROUTINE boddec


SUBROUTINE oxacc(Frmrow, Torow)
   USE hspf_scratch_crhox, ONLY: &
         nexits, &
         oxcf1, &
         oxcf2, &
         oxcf3, &
         oxcf4, &
         oxif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in subroutine group oxrx for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i8, i9

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i8 = 8
   i9 = 9

   !     handle flux groups dealing with reach-wide variables
   CALL accvec(i2, OXif(1, Frmrow), OXif(1, Torow))

   CALL accvec(i2, OXcf1(1, Frmrow), OXcf1(1, Torow))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, 2
         CALL accvec(NExits, OXcf2(1, i, Frmrow), OXcf2(1, i, Torow))
      END DO
   END IF

   CALL accvec(i9, OXcf3(1, Frmrow), OXcf3(1, Torow))

   CALL accvec(i8, OXcf4(1, Frmrow), OXcf4(1, Torow))

END SUBROUTINE oxacc


SUBROUTINE oxben(Brbod, Benod, Tw, Depcor, Scrfac, Tcben, Expod, Exprel, Dox, Bod, Doben, Bodbnr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate benthal oxygen demand and benthal release of BOD

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN), DIMENSION(2) :: Brbod
   REAL, INTENT(IN) :: Benod
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Depcor
   REAL, INTENT(IN) :: Scrfac
   REAL, INTENT(IN) :: Tcben
   REAL, INTENT(IN) :: Expod
   REAL, INTENT(IN) :: Exprel
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Bod
   REAL, INTENT(OUT) :: Doben
   REAL, INTENT(OUT) :: Bodbnr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BRBOD  - ???
   !     BENOD  - ???
   !     TW     - water temperature in degrees C
   !     DEPCOR - ???
   !     SCRFAC - ???
   !     TCBEN  - ???
   !     EXPOD  - ???
   !     EXPREL - ???
   !     DOX    - dissolved oxygen concentration in mg/l
   !     BOD    - ???
   !     DOBEN  - ???
   !     BODBNR - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: benox, relbod

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate amount of dissolved oxygen required to satisfy
   !     benthal oygen demand (mg/m2.ivl)
   IF (-Expod * Dox < -1000) THEN
      !       catch possible underflow error here -- pbd
      benox = 0.0
   ELSE
      benox = Benod * (Tcben**(Tw - 20.0)) * (1.0 - exp(-Expod * Dox))
   END IF

   !     adjust dissolved oxygen state variable to acount for oxygen
   !     lost to benthos, and compute concentration flux
   Doben = Dox
   Dox = Dox - benox * Depcor
   IF (Dox >= 0.001) Doben = benox * Depcor
   IF (Dox < 0.001) Dox = 0.0

   !     calculate benthal release of bod; release is a function of
   !     dissolved oxygen (dox) and a step function of stream velocity;
   !     brbod(1) is the aerobic benthal release rate; brbod(2) is the
   !     base increment to benthal release under decreasing do
   !     concentration; relbod is expressed as mg bod/m2.ivl
   relbod = (Brbod(1) + Brbod(2) * exp(-Exprel * Dox)) * Scrfac

   !     add release to bod state variable and compute concentration flux
   Bod = Bod + relbod * Depcor
   Bodbnr = relbod * Depcor

END SUBROUTINE oxben


SUBROUTINE oxprt(Lev, Printu, Facta, Factb, Fluxid, Unitfg, Binu)
   USE hspf_scratch_crhox, ONLY: &
         bflag, &
         datim, &
         dopfg, &
         messu, &
         msgfl, &
         nexits, &
         oxcf1, &
         oxcf2, &
         oxcf3, &
         oxcf4, &
         oxif, &
         oxst, &
         oxst2, &
         oxwcnt, &
         pflag, &
         rchno
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units
   !     and print out results
   !     Note: local arrays have same dimensions as corresponding arrays
   !      in osv, except for dropping of dimension lev, where applicable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   REAL, INTENT(IN) :: Facta
   REAL, INTENT(IN) :: Factb
   CHARACTER(4), INTENT(IN) :: Fluxid
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     FACTA  - ???
   !     FACTB  - ???
   !     FLUXID - ???
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, i8, i9, ix, j, jlen
   REAL, DIMENSION(25 + NExits * 2) :: aprint
   REAL :: boddif, bodin, doxdif, doxin, prbod, prbods, prdox, prdoxs
   CHARACTER(16), DIMENSION(7) :: ccflx3, ccflx4
   CHARACTER(256), DIMENSION(25 + NExits * 2) :: chead
   INTEGER, DIMENSION(25 + NExits * 2) :: clen
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(2) :: pcflx1, piflx, proxst
   REAL, DIMENSION(5, 2) :: pcflx2
   REAL, DIMENSION(9) :: pcflx3
   REAL, DIMENSION(8) :: pcflx4
   CHARACTER(16) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, intchr, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i8 = 8
   i9 = 9

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   ccflx3(1) = "DOXFLUX-REAER"
   ccflx3(2) = "DOXFLUX-BODDEC"
   ccflx3(3) = "DOXFLUX-BENTHAL"
   ccflx3(4) = "DOXFLUX-NITR"
   ccflx3(5) = "DOXFLUX-PHYTO"
   ccflx3(6) = "DOXFLUX-ZOO"
   ccflx3(7) = "DOXFLUX-BENTHIC"
   ccflx4(1) = "BODFLUX-BODDEC"
   ccflx4(2) = "BODFLUX-BENTHAL"
   ccflx4(3) = "BODFLUX-SINK"
   ccflx4(4) = "BODFLUX-DENITR"
   ccflx4(5) = "BODFLUX-PHYTO"
   ccflx4(6) = "BODFLUX-ZOO"
   ccflx4(7) = "BODFLUX-BENTHIC"

   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(unitid, 99016) Fluxid(1:3)
      99016 FORMAT(5X, a3)
   END IF

   !     convert variables to external units

   !     Rchres-wide variables

   !     inflow fluxes
   CALL trnvec(i2, OXif(1, Lev), Facta, Factb, piflx)

   !     computed fluxes
   CALL trnvec(i2, OXcf1(1, Lev), Facta, Factb, pcflx1)

   CALL trnvec(i9, OXcf3(1, Lev), Facta, Factb, pcflx3)

   CALL trnvec(i8, OXcf4(1, Lev), Facta, Factb, pcflx4)

   !     storages
   CALL trnvec(i2, OXst2(1, 1), Facta, Factb, proxst)

   !     *** this cant be done here as rdox and rbod will not be accumulated
   !     *** correctly ************************
   !     *** i will try rqual, jlk 9/83 ***
   !     rdox= dox*vol
   !     rbod= bod*vol

   prdox = OXst2(1, 1) * Facta
   prbod = OXst2(2, 1) * Facta
   prdoxs = OXst2(1, Lev) * Facta
   prbods = OXst2(2, Lev) * Facta

   IF (NExits > 1) THEN
      !       exit-specific variables
      DO i = 1, 2
         CALL trnvec(NExits, OXcf2(1, i, Lev), Facta, Factb, pcflx2(1, i))
      END DO
   END IF

   !     do printout on unit printu

   !     dissolved oxygen printout

   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** OXRX ***")
      WRITE(Printu, 99002)
      99002 FORMAT(/, 3X, "DISSOLVED OXYGEN")
      WRITE(Printu, 99003)
      WRITE(Printu, 99004) OXst(1)
      WRITE(Printu, 99005) Fluxid, proxst(1)
      WRITE(Printu, 99006) Fluxid
      IF (DOpfg == 0) THEN
         WRITE(Printu, 99007) piflx(1)
      ELSE
         WRITE(Printu, 99008) pcflx3(9)
         99008 FORMAT(5X, "INFLOW FROM PRECIP", 6X, 1PE10.3)
         WRITE(Printu, 99009) piflx(1)
         99009 FORMAT(5X, "TOTAL INFLOW", 12X, 1PE10.3)
      END IF
      WRITE(Printu, 99010)
      99010 FORMAT(68X, "BENTHAL", 4X, "NITRIFI-", 6X, "PHYTO.", 8X, "ZOO.", "  BENTH.ALG.")
      WRITE(Printu, 99011)
      99011 FORMAT(5X, "OTHER GAINS/LOSSES", 11X, "TOTAL  REAERATION", "   BOD DECAY", 6X, &
            "DEMAND", &
            & 6X, "CATION", 6X, "GROWTH", 7X, "RESP.", 6X, "GROWTH")
      WRITE(Printu, 99012) pcflx3(8), (pcflx3(j), j = 1, 7)

      IF (NExits > 1) THEN
         WRITE(Printu, 99014)(j, j = 1, NExits)
         WRITE(Printu, 99015) pcflx1(1), (pcflx2(j, 1), j = 1, NExits)
      ELSE
         WRITE(Printu, 99013) pcflx1(1)
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = OXst(1)
      chead(acnt) = "DOXCONC"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = proxst(1)
      chead(acnt) = "DOXSTOR"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = piflx(1)
      chead(acnt) = "DOXIN"
      clen(acnt) = len_trim(chead(acnt))
      IF (DOpfg > 0) THEN
         acnt = acnt + 1
         aprint(acnt) = pcflx3(9)
         chead(acnt) = "DOXIN-PREC"
         clen(acnt) = len_trim(chead(acnt))
      END IF
      acnt = acnt + 1
      aprint(acnt) = pcflx3(8)
      chead(acnt) = "DOXFLUX-TOT"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 7
         acnt = acnt + 1
         aprint(acnt) = pcflx3(i)
         chead(acnt) = ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = pcflx1(1)
      chead(acnt) = "DOXOUTTOT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i, 1)
            chead(acnt) = "DOXOUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     material balance
   doxin = piflx(1) + pcflx3(1)
   doxdif = doxin + pcflx3(2) + pcflx3(3) + pcflx3(4) + pcflx3(5) + pcflx3(6) + pcflx3(7) &
         & - pcflx1(1)
   i = 3
   CALL balchk(i, RChno, DAtim, MEssu, Printu, MSgfl, prdoxs, prdox, doxin, doxdif, unitid, i1, &
         & OXwcnt)

   !     bod printout

   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(Printu, 99017)
      99017 FORMAT(/, 3X, "BIOCHEMICAL OXYGEN DEMAND")
      WRITE(Printu, 99003)
      WRITE(Printu, 99004) OXst(2)
      WRITE(Printu, 99005) Fluxid, proxst(2)
      WRITE(Printu, 99006) Fluxid
      WRITE(Printu, 99007) piflx(2)
      WRITE(Printu, 99018)
      99018 FORMAT(56X, "BENTHAL", 15X, "DENITRIF-", 6X, "PHYTO.", 8X, "ZOO.", "  BENTH.ALG.")
      WRITE(Printu, 99019)
      99019 FORMAT(5X, "OTHER GAINS/LOSSES", 11X, "TOTAL       DECAY", 5X, "RELEASE", 8X, &
            &"SINK     ICATION", 3(7X, "DEATH"))
      WRITE(Printu, 99012) pcflx4(8), (pcflx4(j), j = 1, 7)

      IF (NExits > 1) THEN
         WRITE(Printu, 99014)(j, j = 1, NExits)
         WRITE(Printu, 99015) pcflx1(2), (pcflx2(j, 2), j = 1, NExits)
      ELSE
         WRITE(Printu, 99013) pcflx1(2)
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = OXst(2)
      chead(acnt) = "BODCONC"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = proxst(2)
      chead(acnt) = "BODSTOR"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = piflx(2)
      chead(acnt) = "BODIN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pcflx4(8)
      chead(acnt) = "BODFLUX-TOT"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 7
         acnt = acnt + 1
         aprint(acnt) = pcflx4(i)
         chead(acnt) = ccflx4(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = pcflx1(2)
      chead(acnt) = "BODOUTTOT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i, 2)
            chead(acnt) = "BODOUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     material balance
   bodin = piflx(2) + pcflx4(2) + pcflx4(5) + pcflx4(6) + pcflx4(7)
   boddif = bodin + pcflx4(1) + pcflx4(3) + pcflx4(4) - pcflx1(2)
   i = 3
   CALL balchk(i, RChno, DAtim, MEssu, Printu, MSgfl, prbods, prbod, bodin, boddif, unitid, i1, &
         & OXwcnt)

   IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(7) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'OXRX    ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "OXRX    ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(7) = -BFlag(7)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'OXRX    ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "OXRX    ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99003 FORMAT(/, 3X, "STATE VARIABLES")
   99004 FORMAT(5X, "CONCENTRATION  (MG/L)", 15X, 1PE10.3)
   99005 FORMAT(/, 5X, "STORAGE (", a3, ")", 11X, 1PE10.3)
   99006 FORMAT(/, 3X, "FLUXES (", a3, ")")
   99007 FORMAT(5X, "INFLOW", 18X, 1PE10.3)
   99012 FORMAT(7X, "(POS. INDICATES GAIN)", 1X, 8(1PE10.3, 2X))
   99013 FORMAT(/, 5X, "OUTFLOW", 17X, 1PE10.3)
   99014 FORMAT(/, 5X, "OUTFLOWS", 21X, "TOTAL", 6X, "INDIVIDUAL GATE OUTFLOWS", /, " ", 31X, &
         &"OUTFLOW", 5(2X, i10))
   99015 FORMAT(29X, 6(1PE10.3, 2X))

END SUBROUTINE oxprt


SUBROUTINE oxrb
   USE hspf_scratch_crhox, ONLY: &
         ivl1, &
         nexits, &
         oxcf1, &
         oxcf1x, &
         oxcf2, &
         oxcf2x, &
         oxcf3, &
         oxcf3x, &
         oxcf4, &
         oxcf4x, &
         oxif, &
         rcoxfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group oxrx

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 2
      IF (OXcf1x(i) >= 1) PAd(OXcf1x(i) + IVl1) = OXcf1(i, 1)
      IF (RCoxfp(i) >= 1) PAd(RCoxfp(i) + IVl1) = OXif(i, 1)
   END DO

   IF (NExits > 1) THEN
      DO j = 1, 2
         DO i = 1, NExits
            IF (OXcf2x(i, j) >= 1) PAd(OXcf2x(i, j) + IVl1) = OXcf2(i, j, 1)
         END DO
      END DO
   END IF

   DO i = 1, 9
      IF (OXcf3x(i) >= 1) PAd(OXcf3x(i) + IVl1) = OXcf3(i, 1)
   END DO
   DO i = 1, 8
      IF (OXcf4x(i) >= 1) PAd(OXcf4x(i) + IVl1) = OXcf4(i, 1)
   END DO

END SUBROUTINE oxrb


SUBROUTINE oxrp
   USE hspf_scratch_crhox, ONLY: &
         ivl1, &
         oxst, &
         oxstx, &
         satdo, &
         satfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group oxrx

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 2
      IF (OXstx(i) >= 1) PAd(OXstx(i) + IVl1) = OXst(i)
   END DO

   IF (SAtfp >= 1) PAd(SAtfp + IVl1) = SAtdo

END SUBROUTINE oxrp


!     4.2(3).10.3.6

SUBROUTINE oxrst(Lev)
   USE hspf_scratch_crhox, ONLY: &
         nexits, &
         oxcf1, &
         oxcf2, &
         oxcf3, &
         oxcf4, &
         oxif, &
         oxst2
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for subroutine group oxrx

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OXRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i8, i9

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i8 = 8
   i9 = 9
   !     handle flux groups dealing with reach-wide variables
   CALL setvec(i2, 0.0, OXif(1, Lev))

   CALL setvec(i2, 0.0, OXcf1(1, Lev))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, 2
         CALL setvec(NExits, 0.0, OXcf2(1, i, Lev))
      END DO
   END IF

   CALL setvec(i9, 0.0, OXcf3(1, Lev))

   CALL setvec(i8, 0.0, OXcf4(1, Lev))

   !     save storages for balance checks
   OXst2(1, Lev) = OXst2(1, 1)
   OXst2(2, Lev) = OXst2(2, 1)

END SUBROUTINE oxrst
