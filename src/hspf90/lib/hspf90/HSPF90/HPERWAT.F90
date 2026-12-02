SUBROUTINE ppwatr(Sdatim, Ndamon, Osvrec)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplpw, ONLY: &
         agws, &
         awc, &
         belv, &
         bgws, &
         cannam, &
         cepe, &
         ceps, &
         cepsc, &
         cepscm, &
         crdepm, &
         crpawd, &
         crpdat, &
         crprdp, &
         crpstg, &
         day, &
         delt, &
         delt60, &
         delta, &
         fdcap, &
         fldcap, &
         fsmsfg, &
         gwdatm, &
         gwel, &
         gwvs, &
         hwtfg, &
         iffcfg, &
         ifrdfg, &
         ifws, &
         ifwsc, &
         infilt, &
         intfw, &
         intfwm, &
         intgrl, &
         irawdm, &
         irc, &
         irchno, &
         ircm, &
         irdate, &
         irdura, &
         irpm1, &
         irpm2, &
         irrate, &
         irrcf1, &
         irrcf2, &
         irrcf3, &
         irrgfg, &
         irrsrc, &
         irrtgt, &
         kgw, &
         lelfac, &
         lelv, &
         llgws, &
         lsno, &
         lzetp, &
         lzetpm, &
         lzfrac, &
         lzs, &
         lzsn, &
         melev, &
         messu, &
         mon, &
         msgfl, &
         ncanpy, &
         ncrp, &
         ndays, &
         nscols, &
         nsked, &
         nsrows, &
         nsur, &
         nsurm, &
         nxtmon, &
         pcw, &
         pers, &
         pgw, &
         pwecnt, &
         pwpm1, &
         pwpm2, &
         pwpm3, &
         pwpm5, &
         pwst5, &
         pwwcnt, &
         rlzrat, &
         rtopfg, &
         rzws, &
         rzwsc, &
         selv, &
         smsfg, &
         snowfg, &
         soild, &
         soilm, &
         srexp, &
         srrc, &
         suret, &
         surs, &
         surtab, &
         szonfg, &
         tgws, &
         uelfac, &
         uelv, &
         ulgws, &
         upgw, &
         uunits, &
         uzra, &
         uzs, &
         uzsn, &
         uzsnm, &
         vawdfg, &
         vcrdfg, &
         vcsfg, &
         vifwfg, &
         vircfg, &
         vlefg, &
         vnnfg, &
         vuzfg, &
         wiltp, &
         wiltpt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for pwater section of module perlnd

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(OUT) :: Osvrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - start date of run
   !     NDAMON - number of days in each month
   !     OSVREC - number of OSV records needed for PWATER
   !              3 if IFFCFG= 1
   !              3 if IFFCFG= 2

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: agwrc, agwsmx, pfac, r, uelvm
   INTEGER :: annflg, i, id, j, lncan, n, nval, rdflag, sclu, sgrp, stabno, tbno, tbsb
   CHARACTER(4) :: blnk
   REAL, DIMENSION(3) :: irrfrc, irrtot
   INTEGER, DIMENSION(3) :: irrpri
   REAL, DIMENSION(6) :: pelev
   REAL, DIMENSION(140) :: rval

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: calcpers, dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cropdt, itable, omsg, omsti, omstr, pirstf, rtable, solda2, solda3, soldat, stdate, &
         & sutabl, zipr

   !     + + + HISTORY + + +
   !     2002  THJ added optional LZET method for IHM; selected with VLEFG = 2,3
   !     5/2004 brb added optional infiltration redistribution method to LZONE
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 303

   IF (OUtlev > 1) THEN
      !       processing section message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PWATER")
   END IF

   !     warning message counter initialization
   PWwcnt(1) = 0

   !     error message counter initialization
   PWecnt(1) = 0
   PWecnt(2) = 0

   !     table of coordinates for function used to
   !     evaluate upper zone behavior
   UZra(1) = 0.0
   UZra(2) = 1.25
   UZra(3) = 1.50
   UZra(4) = 1.75
   UZra(5) = 2.00
   UZra(6) = 2.10
   UZra(7) = 2.20
   UZra(8) = 2.25
   UZra(9) = 2.5
   UZra(10) = 4.0

   INtgrl(1) = 0.0
   INtgrl(2) = 1.29
   INtgrl(3) = 1.58
   INtgrl(4) = 1.92
   INtgrl(5) = 2.36
   INtgrl(6) = 2.81
   INtgrl(7) = 3.41
   INtgrl(8) = 3.8
   INtgrl(9) = 7.1
   INtgrl(10) = 3478.0

   !     initialize flag state variables
   SMsfg = 0
   FSmsfg = 0

   !     initialize some other variables
   RLzrat = -1.0E30
   LZfrac = -1.0E30
   BGws = 0.0

   !     initialize fluxes that may not be used
   SUret = 0.0
   CEpe(2) = 0.0
   CEpe(3) = 0.0
   CEpe(4) = 0.0
   CEpe(5) = 0.0

   !     default to single interception layer
   !     '0' means multiple canopy feature is not in use
   NCanpy = 0

   !     process values in table - type pwat-parm1
   tbno = 13
   tbsb = 1
   nval = 14
   CALL itable(tbno, tbsb, nval, UUnits, PWpm1)

   !     check to see if we need to read pwat-parm4
   rdflag = 0
   DO i = 4, 9
      !         parm is constant - need table
      IF (PWpm1(i) == 0) rdflag = 1
   END DO

   !     set OSVREC based on IFFCFG
   IF (IFfcfg == 1) THEN
      !       pstemp not needed
      Osvrec = max(Osvrec, 3)
   ELSE
      !       need pstemp
      Osvrec = max(Osvrec, 3)
   END IF

   !     check IFRDFG to ensure it isn't 1 or 2
   IF (IFrdfg == 1 .OR. IFrdfg == 2) THEN
      !       error
      CALL omsti(IFrdfg)
      sgrp = 18
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     process values in table - type pwat-parm2
   tbno = 14
   tbsb = 1
   nval = 7
   CALL rtable(tbno, tbsb, nval, UUnits, PWpm2)

   !     convert to internal units
   INfilt = INfilt * DElt60

   !     groundwater recession parameters
   agwrc = PWpm2(7)
   KGw = 1.0 - agwrc**(DElt60 / 24.0)

   !     process values in table - type pwat-parm3
   tbno = 15
   tbsb = 1
   nval = 7
   CALL rtable(tbno, tbsb, nval, UUnits, PWpm3)

   IF (rdflag == 1) THEN
      !       process values in table - type pwat-parm4
      tbno = 16
      tbsb = 1
      nval = 6
      CALL rtable(tbno, tbsb, nval, UUnits, rval)
      CEpsc(1) = rval(1)
      UZsn = rval(2)
      NSur = rval(3)
      INtfw = rval(4)
      IRc = rval(5)
      LZetp = rval(6)
   ELSE
      !       dummy values until dayval is called on first interval
      DO i = 1, 10
         PWst5(i) = 0.0
      END DO
   END IF

   !     table PWAT-CANOPY
   !     if NCANPY = 1-5 then table-type PWAT-CANOPY is expected
   !     that number of times
   DO i = 1, NCanpy
      !       initialize variables first
      blnk = "    "
      READ(blnk, "(A4)") CAnnam(1, i)
      READ(blnk, "(A4)") CAnnam(2, i)
      READ(blnk, "(A4)") CAnnam(3, i)
      CEpsc(i) = 0.0
      CEps(i) = 0.0
   END DO
   DO i = 1, NCanpy
      tbno = 40
      nval = 6
      CALL rtable(tbno, i, nval, UUnits, rval)
      id = INT(rval(1), KIND=KIND(id))
      IF (id > 0) THEN
         CAnnam(1, id) = rval(2)
         CAnnam(2, id) = rval(3)
         CAnnam(3, id) = rval(4)
         CEpsc(id) = rval(5)
         CEps(id) = rval(6)
      END IF
   END DO

   !     process values in table - type pwat-parm5
   !     fzg and fzgl - frozen ground parameters for
   !     corps of engineers - chicago district 10/93
   tbno = 17
   tbsb = 1
   nval = 2
   CALL rtable(tbno, tbsb, nval, UUnits, PWpm5)

   IF (HWtfg == 1) THEN
      !       process values in table - type pwat-parm6
      !       high water table parameters for sfwmd - 7/95
      tbno = 18
      tbsb = 1
      nval = 6
      CALL rtable(tbno, tbsb, nval, UUnits, rval)
      !         snow is inactive - use this value
      !         already using value from snow-parm1
      IF (SNowfg == 0) MElev = rval(1)
      BElv = rval(2)
      GWdatm = rval(3)
      PCw = rval(4)
      PGw = rval(5)
      UPgw = rval(6)

      SElv = MElev * 12 - GWdatm
      BElv = BElv - GWdatm

      !       process values in table - type pwat-parm7
      tbno = 19
      tbsb = 1
      nval = 7
      CALL rtable(tbno, tbsb, nval, UUnits, rval)

      stabno = INT(rval(1), KIND=KIND(stabno))
      SRrc = rval(2)
      SRexp = rval(3)
      IFwsc = rval(4)
      DElta = rval(5)
      UElfac = rval(6)
      LElfac = rval(7)

      !       convert src to internal units (/ivl)
      SRrc = SRrc**DElt60

   ELSE
      !       no high water table
      GWel = -1.0E30

      IF (RTopfg == 3) THEN
         !         process values in table - type pwat-parm7
         tbno = 19
         tbsb = 1
         nval = 1
         CALL rtable(tbno, tbsb, nval, UUnits, rval)

         stabno = INT(rval(1), KIND=KIND(stabno))
      END IF
   END IF

   !       process ftable
   IF (RTopfg == 3) CALL sutabl(stabno, DElt60, NSrows, NScols, SUrtab)

   IF (VCsfg == 1) THEN
      !       get monthly interception storage capacity - table-type mon-intercep
      IF (NCanpy == 0) THEN
         lncan = 1
      ELSE
         lncan = NCanpy
      END IF
      DO i = 1, lncan
         tbno = 21
         tbsb = i
         nval = 12
         CALL rtable(tbno, tbsb, nval, UUnits, CEpscm(1, i))
      END DO
   END IF

   IF (VUzfg == 1) THEN
      !       get monthly values of uzsn - table-type mon-uzsn
      tbno = 22
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, UZsnm)
   END IF

   IF (VNnfg == 1) THEN
      !       get monthly values of manning's n - table-type mon-manning
      tbno = 23
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, NSurm)
   END IF

   IF (VIfwfg == 1) THEN
      !       get monthly interflow inflow params - table-type mon-interflw
      tbno = 24
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, INtfwm)
   END IF

   IF (VIrcfg == 1) THEN
      !       get monthly interflow recession constant - table-type mon-irc
      tbno = 25
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, IRcm)
   END IF

   !     VLEFG= 2,3 = optional lzet method for IHM
   IF ((VLefg == 1) .OR. (VLefg == 3)) THEN
      !       get monthly lower zone e-t parm - table-type mon-lzetparm
      tbno = 26
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, LZetpm)
   END IF

   IF (IRrgfg >= 1) THEN
      !       need irrigation parameters

      IF ((IRrgfg == 2) .OR. (IRrgfg == 3)) THEN
         !         process values in table - type irrig-parm1
         tbno = 33
         tbsb = 1
         nval = 5
         CALL itable(tbno, tbsb, nval, UUnits, IRpm1)
      END IF

      !       process values in table - type irrig-parm2
      tbno = 34
      tbsb = 1
      nval = 8
      CALL rtable(tbno, tbsb, nval, UUnits, IRpm2)

      !       process values in table - type irrig-source
      tbno = 35
      tbsb = 1
      nval = 7
      CALL rtable(tbno, tbsb, nval, UUnits, rval)

      !       initialize source array
      i = 9
      r = 0.0
      CALL zipr(i, r, IRrsrc)

      !       retrieve user-input source priority fraction
      DO i = 1, 3
         n = 2 * (i - 1) + 1
         irrpri(i) = INT(rval(n), KIND=KIND(irrpri(i)))
         irrfrc(i) = rval(n + 1)
         !         initialize total fraction for each priority level
         irrtot(i) = 0.0
      END DO
      IRchno = int(rval(7) + 0.01)

      IF (irrpri(3) >= 1) THEN
         !         irrigation withdrawals are being made from a rchres
         !         turn on global irrigation flag
         i = 1
         CALL pirstf(i)
      END IF

      !       fill source array
      DO i = 1, 3
         IF (irrpri(i) >= 1) THEN
            !           this source is being used
            IRrsrc(i, irrpri(i)) = irrfrc(i)
            !           also track total fraction for each priority level
            irrtot(irrpri(i)) = irrtot(irrpri(i)) + irrfrc(i)
         END IF
      END DO

      !       normalize fractions for each priority level
      DO i = 1, 3
         IF ((irrtot(i) > 0.0) .AND. (irrtot(i)/=1.0)) THEN
            !           normalize this level
            DO j = 1, 3
               IRrsrc(i, j) = IRrsrc(i, j) / irrtot(i)
            END DO
         END IF
      END DO

      !       process values in table - type irrig-target
      tbno = 36
      tbsb = 1
      nval = 5
      CALL rtable(tbno, tbsb, nval, UUnits, IRrtgt)

      !       check sum of fractions
      r = 0.0
      DO i = 1, 5
         r = r + IRrtgt(i)
      END DO
      IF (abs(r - 1.0) > 1.0E-5) THEN
         !           error - fractions do not sum to one
         sgrp = 17
         CALL omstr(IRrtgt(1))
         CALL omstr(IRrtgt(2))
         CALL omstr(IRrtgt(3))
         CALL omstr(IRrtgt(4))
         CALL omstr(IRrtgt(5))
         CALL omstr(r)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      IF ((IRrgfg == 3) .AND. (NSked >= 1)) THEN
         !         process values in table - type irrig-sched
         tbno = 37
         tbsb = 1
         nval = NSked * 7
         CALL rtable(tbno, tbsb, nval, UUnits, rval)

         !         place values into proper arrays
         DO i = 1, NSked
            n = (i - 1) * 7 + 1

            !           date of beginning of application
            IRdate(1, i) = int(rval(n) + 0.01)
            IRdate(2, i) = int(rval(n + 1) + 0.01)
            IRdate(3, i) = int(rval(n + 2) + 0.01)
            IRdate(4, i) = int(rval(n + 3) + 0.01)
            IRdate(5, i) = int(rval(n + 4) + 0.01)

            !           check date
            IF (IRdate(1, i) == 0) THEN
               !             annual application - dummy year
               IRdate(1, i) = Sdatim(1)
               annflg = 1
            END IF
            CALL stdate(Ndamon, MEssu, MSgfl, ECount, IRdate(1, i))
            !             reset year for annual application
            IF (annflg == 1) IRdate(1, i) = 0

            !           duration in minutes of application
            IRdura(i) = int(rval(n + 5) + 0.0001)

            !           convert hourly rate to internal units
            IF (IRdura(i) >= DElt) THEN
               !             application duration is at least a complete interval
               IRrate(i) = rval(n + 6) * DElt60
            ELSE
               !             application is only part of interval - use full amount
               IRrate(i) = rval(n + 6) * IRdura(i) / 60.0
            END IF
         END DO
      END IF

      IF (IRrgfg == 2) THEN
         !         using crop demand method

         !         get soil layer depths and masses - table-type soil-data
         CALL soldat(UUnits, SOilm, SOild)

         IF (SZonfg == 1) THEN
            !           field capacity and wilting point differ by layers

            !           get wilting point for each layer - table-type soil-data2
            CALL solda2(UUnits, WIltpt)
            !           convert from in/in or in/cm to inches
            DO i = 1, 4
               WIltpt(i) = WIltpt(i) * SOild(i)
            END DO

            !           get field capacity for each layer - table-type soil-data3
            CALL solda3(UUnits, FDcap)

            DO i = 1, 4
               AWc(i) = FDcap(i) - WIltpt(i) / SOild(i)
            END DO
         ELSE
            !           field capacity and wilting point same for all layers - already
            !           input in table-type irrig-parm2
            DO i = 1, 4
               AWc(i) = FLdcap - WIltp
               WIltpt(i) = WIltp * SOild(i)
               FDcap(i) = FLdcap
            END DO
         END IF

         !         get crop season dates - table-type crop-dates
         CALL cropdt(MEssu, MSgfl, UUnits, ECount, NCrp, CRpdat)

         IF ((VCrdfg == 2) .OR. (VAwdfg == 2)) THEN
            !           using stages of crop seasons for crdep and irawd

            DO i = 1, NCrp
               !             get stage fractions for each season
               tbno = 31
               tbsb = i
               nval = 4
               CALL rtable(tbno, tbsb, nval, UUnits, rval)
               DO j = 1, 4
                  CRpstg(j, i) = rval(j)
               END DO

               !             get seasonal parameters for each crop
               tbno = 32
               tbsb = i
               nval = 6
               CALL rtable(tbno, tbsb, nval, UUnits, rval)
               DO j = 1, 4
                  CRpawd(j, i) = rval(j)
               END DO
               DO j = 1, 2
                  CRprdp(j, i) = rval(j + 4)
               END DO
            END DO

         END IF

         IF (VCrdfg == 1) THEN
            !           get monthly values of crdep - table-type mon-irr-crdp
            tbno = 38
            tbsb = 1
            nval = 12
            CALL rtable(tbno, tbsb, nval, UUnits, CRdepm)
         END IF

         IF (VAwdfg == 1) THEN
            !           get monthly values of irawd - table-type mon-irr-awd
            tbno = 39
            tbsb = 1
            nval = 12
            CALL rtable(tbno, tbsb, nval, UUnits, IRawdm)
         END IF

      END IF

   ELSE
      !       initialize unused fluxes to zero
      i = 2
      r = 0.0
      CALL zipr(i, r, IRrcf1)
      i = 3
      CALL zipr(i, r, IRrcf2)
      i = 6
      CALL zipr(i, r, IRrcf3)
   END IF

   !     initial conditions

   !     process values in table-type pwat-state1
   tbno = 20
   tbsb = 1
   nval = 7
   CALL rtable(tbno, tbsb, nval, UUnits, rval)
   IF (NCanpy == 0) THEN
      !       '0' means multiple canopy feature is not in use,
      !       initial storages are set in this table
      !       (otherwise initial storages are set in pwat-canopy)
      CEps(1) = rval(1)
      DO i = 2, 5
         CEps(i) = 0.0
      END DO
   END IF
   SUrs = rval(2)
   UZs = rval(3)
   IFws = rval(4)
   LZs = rval(5)
   AGws = rval(6)
   GWvs = rval(7)

   TGws = AGws
   RZws = 0.0
   RZwsc = 0.0

   !       '0' means multiple canopy feature is not in use,
   !       default to single interception layer
   IF (NCanpy == 0) NCanpy = 1

   IF (HWtfg == 1) THEN
      !       compute initial value of groundwater elevation

      !         upper zone nominal storage is variable
      IF (VUzfg == 1) UZsn = dayval(UZsnm(MOn), UZsnm(NXtmon), DAy, NDays)

      !       compute elevations
      LElv = SElv - LElfac * LZsn / PCw
      UElv = SElv - (UElfac * UZsn + IFwsc) / UPgw

      !       compute equivalent groundwater storages
      LLgws = LElv * (PCw + PGw)
      ULgws = LLgws + (UElv - LElv) * PGw
      IF (BElv > UElv) THEN
         !         base elevation in upper region
         BGws = ULgws + (BElv - UElv) * UPgw
      ELSE IF (BElv > LElv) THEN
         !         base elevation in lower region
         BGws = LLgws + (BElv - LElv) * PGw
      ELSE
         !         base elevation in groundwater region
         BGws = BElv * (PCw + PGw)
      END IF
      TGws = AGws + BGws

      !       compute groundwater elevation relative to datum
      IF (TGws <= LLgws) THEN
         !         below lower influence level
         GWel = TGws / (PCw + PGw)
      ELSE IF (TGws <= ULgws) THEN
         !         between lower and upper influence levels
         GWel = LElv + (TGws - LLgws) / PGw
      ELSE
         !         above upper influence level
         GWel = UElv + ((TGws - ULgws) + IFws + UZs) / UPgw
      END IF
      GWel = GWel

      !       write out elevations and critical gw storages

      !       write header
      WRITE(MEssu, 99003)
      99003 FORMAT(/, " CRITICAL GW ELEVATIONS AND STORAGES")

      !       write elevations
      WRITE(MEssu, 99004)
      99004 FORMAT(/, "      SELV      UELV      LELV      BELV    GWDATM", "      GWEL")
      IF (UUnits == 1) THEN
         !         english units
         WRITE(MEssu, 99005)
         99005 FORMAT(6(8X, "FT"))
         pfac = 12.0
      ELSE
         !         metric units
         WRITE(MEssu, 99006)
         99006 FORMAT(6(9X, "M"))
         pfac = 39.4
      END IF
      pelev(1) = (SElv + GWdatm) / pfac
      pelev(2) = (UElv + GWdatm) / pfac
      pelev(3) = (LElv + GWdatm) / pfac
      pelev(4) = (BElv + GWdatm) / pfac
      pelev(5) = GWdatm / pfac
      pelev(6) = (GWel + GWdatm) / pfac
      WRITE(MEssu, 99007)(pelev(n), n = 1, 6)

      !       write critical storages
      WRITE(MEssu, 99008)
      99008 FORMAT(/, "     ULGWS     LLGWS      BGWS")
      IF (UUnits == 1) THEN
         !         english units
         WRITE(MEssu, 99009)
         99009 FORMAT(3(8X, "IN"))
      ELSE
         !         metric units
         WRITE(MEssu, 99010)
         99010 FORMAT(3(8X, "MM"))
      END IF
      WRITE(MEssu, 99007) ULgws, LLgws, BGws

      !       check elevations for proper order
      IF (GWel > SElv) THEN
         !         error - active groundwater storage too high
         !                 compute max for AGWS
         agwsmx = ULgws + (UElfac * UZsn - UZs) + (IFwsc - IFws) - BGws
         CALL omsti(LSno)
         CALL omstr(GWel)
         CALL omstr(SElv)
         CALL omstr(MElev)
         CALL omstr(AGws)
         CALL omstr(agwsmx)
         CALL omstr(ULgws)
         CALL omstr(UElfac)
         CALL omstr(UZsn)
         CALL omstr(UZs)
         CALL omstr(IFwsc)
         CALL omstr(IFws)
         CALL omstr(BGws)
         sgrp = 4
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
      !ccc        IF (LELV .LE. BELV) THEN
      !cccC         error - lower elevation less than base elevation
      !ccc          CALL OMSTI (LSNO)
      !ccc          CALL OMSTR (BELV)
      !ccc          CALL OMSTR (LELV)
      !ccc          CALL OMSTR (SELV)
      !ccc          CALL OMSTR (LELFAC)
      !ccc          CALL OMSTR (LZSN)
      !ccc          CALL OMSTR (PCW)
      !ccc          SGRP= 5
      !ccc          CALL OMSG (MESSU,MSGFL,SCLU,SGRP,
      !ccc     M               ECOUNT)
      !ccc        END IF
      IF (VUzfg == 1) THEN
         !         check all monthlies
         DO i = 1, 12
            uelvm = SElv - (UElfac * UZsnm(i) + IFwsc) / UPgw
            IF (uelvm <= LElv) THEN
               !             error - a monthly upper elevation less than
               !                     lower elevation
               CALL omsti(LSno)
               CALL omsti(i)
               CALL omstr(uelvm)
               CALL omstr(SElv)
               CALL omstr(UElfac)
               CALL omstr(UZsn)
               CALL omstr(IFwsc)
               CALL omstr(UPgw)
               CALL omstr(LElv)
               CALL omstr(LElfac)
               CALL omstr(LZsn)
               CALL omstr(PCw)
               sgrp = 6
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
         END DO
      ELSE IF (UElv <= LElv) THEN
         !         error - upper elevation less than lower elevation
         CALL omsti(LSno)
         CALL omstr(UElv)
         CALL omstr(SElv)
         CALL omstr(UElfac)
         CALL omstr(UZsn)
         CALL omstr(IFwsc)
         CALL omstr(UPgw)
         CALL omstr(LElv)
         CALL omstr(LElfac)
         CALL omstr(LZsn)
         CALL omstr(PCw)
         sgrp = 7
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   IF (AGws < 0.0) THEN
      !       no gw storage is active
      AGws = 0.0
      !         error - gw is below datum - cannot track
      IF (TGws < 0.0) TGws = 0.0
   END IF

   !     total storage in the pls
   PErs = calcpers(NCanpy, CEps, SUrs, IFws, UZs, LZs, TGws)

   IF (OUtlev > 1) THEN
      !       end processing section message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PWATER")
   END IF
   99007 FORMAT(6(f10.3))

END SUBROUTINE ppwatr


SUBROUTINE sutabl(Stabno, Delt60, Nsrows, Nscols, Surtab)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv1_ecount, &
         file => crinv1_file, &
         nftabs => crinv1_nftabs, &
         outlev => crinv1_outlev, &
         tabinx => crinv1_tabinx
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process an FTABLE referred to in the input to the PWATER section
   !     of the PERLND module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stabno
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(INOUT) :: Nsrows
   INTEGER, INTENT(INOUT) :: Nscols
   REAL, INTENT(OUT), DIMENSION(100) :: Surtab

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STABNO - ftable number
   !     DELT60 - simulation time interval in hours
   !     NSROWS - number of rows in ftable
   !     NSCOLS - number of columns in ftable
   !     SURTAB - ftable stored as an array

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION INTERP1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errfg, i, i0, ibase, j, key, keynd, keyst, messu, msgfl, no, sclu, sgrp
   REAL :: pdepth
   REAL, DIMENSION(8) :: rval
   CHARACTER(80) :: ucibf

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getuci, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0

   messu = FIle(1)
   msgfl = FIle(15)
   sclu = 303

   IF (OUtlev > 3) THEN
      !       processing message
      WRITE(messu, 99003) Stabno

      !     + + + OUTPUT FORMATS + + +
      99003 FORMAT(/, " PROCESSING FTABLE NO. ", i3)
   END IF

   !     check that the reference is valid
   no = valno(NFtabs, TAbinx, Stabno)
   IF (no == 0) THEN
      !       error - ftable referred to not found in ftable index
      CALL omsti(Stabno)
      sgrp = 10
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
   ELSE
      !       ftable found - process it
      keyst = TAbinx(no, 2)
      keynd = TAbinx(no, 3)
      !         dump ftable records
      IF (OUtlev > 5) CALL dumper(keyst, keynd, messu)

      key = keyst
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99001, ERR=50) Nsrows, Nscols

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2I5)
      !       check values from heading
      50 IF (Nsrows <= 0) THEN
         !         no rows
         errfg = 1
      ELSE IF (Nscols/=2) THEN
         !         not enough or too many columns
         errfg = 1
      ELSE
         i = Nscols * Nsrows
         IF (i > 100) THEN
            !           too much space required
            errfg = 1
         ELSE
            !           heading values ok
            errfg = 0
         END IF
      END IF

      IF (errfg == 1) THEN
         !         error - ftable must have one or more rows, two columns,
         !         and not more than 100 values
         CALL omsti(Stabno)
         CALL omsti(Nsrows)
         CALL omsti(Nscols)
         sgrp = 11
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      ELSE
         !         process the ftable
         errfg = 0
         pdepth = 0.0

         !         dountil nr= nrows or errfg= 1
         i = 0
         Loop_1_1: DO
            i = i + 1
            IF (key == keynd) THEN
               !             error - no. of rows spec'd for ftable puts it beyond
               !             its end delimiter
               errfg = 1
               CALL omsti(Stabno)
               CALL omsti(Nsrows)
               CALL omsti(keynd)
               sgrp = 12
               CALL omsg(messu, msgfl, sclu, sgrp, ECount)
            ELSE
               !             process the row
               CALL getuci(i0, key, ucibf)
               READ(ucibf, 99002, ERR=55) rval
               99002 FORMAT(8F10.0)

               55 IF (i == 1) THEN
                  !               check that first row is zeroes
                  errfg = 0
                  DO j = 1, Nscols
                     !                   error - nonzero value
                     IF (rval(j) > 0.0) errfg = 1
                  END DO
                  IF (errfg == 1) THEN
                     !                 error - ftable must have first row with all zeroes
                     CALL omsti(Stabno)
                     sgrp = 13
                     CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  END IF
               END IF

               !             check values are not negative
               errfg = 0
               DO j = 1, Nscols
                  !                 negative value
                  IF (rval(j) < 0.0) errfg = 1
               END DO

               IF (errfg == 1) THEN
                  !               error - negative value
                  CALL omsti(Stabno)
                  CALL omsti(i)
                  sgrp = 14
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               END IF

               !             check that depth is not decreasing
               IF (rval(1) < pdepth) THEN
                  !               error - depth must not decrease
                  CALL omsti(i)
                  CALL omsti(Stabno)
                  sgrp = 15
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               END IF

               !             check that outflow fraction is not greater than unity
               IF (rval(2) > 1.0) THEN
                  !               error - outflow fraction too big
                  CALL omsti(i)
                  CALL omsti(Stabno)
                  sgrp = 16
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               END IF

               !             remember depth for processing next row
               pdepth = rval(1)

               !             convert values to internal units
               !             outflow rate
               rval(2) = rval(2) * Delt60

               !             store values in array
               ibase = (i - 1) * Nscols
               DO j = 1, Nscols
                  Surtab(ibase + j) = rval(j)
               END DO
            END IF
            !           loop back for more rows
            IF ((i == Nsrows) .OR. (errfg == 1)) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

   IF (OUtlev > 3) THEN
      WRITE(messu, 99004) Stabno
      99004 FORMAT(/, " FINISHED PROCESSING FTABLE NO. ", i3)
   END IF

END SUBROUTINE sutabl


!     4.2(1).3

SUBROUTINE pwater
   USE hspf_scratch_cplpw, ONLY: &
         agwli, &
         airtfg, &
         airtfp, &
         airtmp, &
         alifp, &
         cepcfp, &
         cepsc, &
         csnofg, &
         datim, &
         day, &
         dayfg, &
         forest, &
         fzg, &
         fzgl, &
         hrfg, &
         hwtfg, &
         icefg, &
         iffcfg, &
         ifwli, &
         ilifp, &
         inffac, &
         infwfp, &
         intfw, &
         irc, &
         ircfp, &
         irrdem, &
         irrgfg, &
         irrifp, &
         irrinp, &
         ivl1, &
         lgtfp, &
         lgtmp, &
         llifp, &
         lsno, &
         lzemfp, &
         lzetp, &
         lzli, &
         messu, &
         mon, &
         msgfl, &
         ncanpy, &
         ndays, &
         nsur, &
         nsurfp, &
         nxtmon, &
         packi, &
         pet, &
         petadj, &
         petifp, &
         petinp, &
         petmax, &
         petmin, &
         pifp, &
         precfp, &
         pstfg, &
         rainf, &
         rnffp, &
         rzws, &
         rzwsc, &
         slifp, &
         snocfp, &
         snocov, &
         snowfg, &
         supy, &
         surli, &
         ulifp, &
         uzli, &
         uzsn, &
         uzsnfp, &
         uzsnm, &
         vcsfg, &
         vifwfg, &
         vircfg, &
         vlefg, &
         vnnfg, &
         vuzfg, &
         wyfp, &
         wyield
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the water budget for a pervious land segment.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, i, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam
   REAL :: prec

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"PERLND", "PWATER"/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, pirrig, pwahwt, pwatrx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get input PET
   !thj      PETINP= PAD(PETIFP+ IVL1)
   reqfg = 2
   tsnam = "PETINP"
   CALL hreqts(PEtifp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PEtinp)

   IF (CSnofg == 1) THEN
      !       snow is being considered - allow for it
      !       find the moisture supplied to interception storage
      !       rainf is rainfall in inches/ivl. adjust for fraction of land
      !       segment covered by snow. WYIELD is the water yielded by the
      !       snowpack in inches/ivl. it has already been adjusted to an
      !       effective yield over the entire land segment

      !       get input time series
      IF (AIrtfg == 0) THEN
         !         get air temperature data
         !thj          AIRTMP= PAD(AIRTFP+ IVL1)
         reqfg = 5
         msecnm = "ATEMP "
         opfgnm = "CSNOFG"
         CALL hreqts(AIrtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, AIrtmp)

         !         air temperatures, in degrees f, are available from atemp
      END IF

      IF (SNowfg == 0) THEN
         !         get snow time series
         !thj          RAINF= PAD(RNFFP+ IVL1)
         reqfg = 5
         msecnm = "SNOW  "
         opfgnm = "CSNOFG"
         tsnam = "RAINF "
         CALL hreqts(RNffp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, RAinf)
         !thj          SNOCOV= PAD(SNOCFP+ IVL1)
         tsnam = "SNOCOV"
         CALL hreqts(SNocfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, SNocov)
         !thj        WYIELD= PAD(WYFP+ IVL1)
         tsnam = "WYIELD"
         CALL hreqts(WYfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, WYield)
         IF (ICefg == 1) THEN
            !           effects of frozen ground are considered
            !thj            PACKI= PAD(PIFP+ IVL1)
            tsnam = "PACKI "
            opfgnm = "ICEFG "
            CALL hreqts(PIfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
                  & msecnm, opfgnm, ICefg, PAcki)
         END IF
         !         the above time series are available from snow
      END IF

      SUpy = RAinf * (1.0 - SNocov) + WYield

      IF (HRfg == 1) THEN
         !         it is time to recalculate intermittently computed numbers

         !         adjustment factor for input pet to account for forest and
         !         snowcover
         PEtadj = (1.0 - FOrest) * (1.0 - SNocov) + FOrest

         IF (AIrtmp < PEtmax) THEN
            !           adjustment factor may be reduced
            IF (AIrtmp < PEtmin) THEN
               !             pet is completely shut off
               PEtadj = 0.0
            ELSE IF (PEtadj > 0.5) THEN
               PEtadj = 0.5
            END IF
         END IF

         IF (ICefg/=1) THEN
            INffac = 1.0
            !           calculate factor to reduce infiltration and percolation
            !           to account for frozen ground
         ELSE IF (IFfcfg == 1) THEN
            !             enhanced version of the original method -
            !             this algorithm defaults to the original result if
            !             the parameters (fzg and fzgl) have the default values
            INffac = 1.0 - FZg * PAcki
            IF (INffac < FZgl) INffac = FZgl
         END IF
         !         petadj and inffac remain unchanged
      END IF

      !       adjust input pet
      PEt = PEtinp * PEtadj
   ELSE
      !       snow is not being considered
      !       all precipitation is assumed to be rain
      !thj        PREC= PAD(PRECFP+ IVL1)
      reqfg = 4
      tsnam = "PREC  "
      opfgnm = "CSNOFG"
      CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, CSnofg, prec)
      SUpy = prec
      PEt = PEtinp
      INffac = 1.0
   END IF

   !     adjust INFFAC based on soil temperature
   IF (HRfg == 1) THEN
      IF (IFfcfg == 2) THEN
         !         optional method - based on lower soil temperature and fzgl
         IF (PStfg == 0) THEN
            !           get soil temperatures from the inpad
            !THJ            LGTMP= PAD(LGTFP+ IVL1)
            reqfg = 5
            tsnam = "PREC  "
            msecnm = "PSTEMP"
            opfgnm = "IFFCFG"
            CALL hreqts(LGtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, IFfcfg, LGtmp)
            !           soil temperatures have been calculated in pstemp
         END IF
         IF (LGtmp <= 0.0) THEN
            !           frozen ground
            INffac = FZgl
         ELSE
            !           not frozen
            INffac = 1.0
         END IF
      END IF
   END IF

   !     Uzsn may be a varying parameter - the code to interpolate its
   !     current value is placed here because UZSN is used in several
   !     places in the code below this point
   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      !         uzsn is allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate uzsn between two values from the
      !         monthly array uzsnm(12)
      !         uzsn does not vary throughout the year and
      !         has been supplied by the run interpreter
      IF (VUzfg == 1) UZsn = dayval(UZsnm(MOn), UZsnm(NXtmon), DAy, NDays)
   END IF

   !     get varying parameter values
   DO i = 1, NCanpy
      IF (CEpcfp(i) > 0 .AND. VCsfg == -1) CEpsc(i) = PAd(CEpcfp(i) + IVl1)
   END DO
   IF (UZsnfp > 0 .AND. VUzfg == -1) UZsn = PAd(UZsnfp + IVl1)
   IF (NSurfp > 0 .AND. VNnfg == -1) NSur = PAd(NSurfp + IVl1)
   IF (INfwfp > 0 .AND. VIfwfg == -1) INtfw = PAd(INfwfp + IVl1)
   IF (IRcfp > 0 .AND. VIrcfg == -1) IRc = PAd(IRcfp + IVl1)
   IF (LZemfp > 0 .AND. VLefg == -1) LZetp = PAd(LZemfp + IVl1)

   !     get lateral inflow timeseries
   IF (SLifp > 0) THEN
      !       surface lateral inflow timseries
      SUrli = PAd(SLifp + IVl1)
   ELSE
      !       surface lateral inflow not considered
      SUrli = 0.0
   END IF

   IF (ILifp > 0) THEN
      !       interflow lateral inflow timseries
      IFwli = PAd(ILifp + IVl1)
   ELSE
      !       interflow lateral not being considered
      IFwli = 0.0
   END IF

   IF (ULifp >= 1) THEN
      !       there is lateral inflow to upper zone
      UZli = PAd(ULifp + IVl1)
   ELSE
      !       no lateral inflow
      UZli = 0.0
   END IF

   IF (LLifp >= 1) THEN
      !       there is lateral inflow to lower zone
      LZli = PAd(LLifp + IVl1)
   ELSE
      !       no lateral inflow
      LZli = 0.0
   END IF

   IF (ALifp > 0) THEN
      !       groundwater lateral inflow timeseries
      AGwli = PAd(ALifp + IVl1)
   ELSE
      !       groundwater lateral inflow not considered
      AGwli = 0.0
   END IF

   IF (IRrgfg >= 1) THEN
      !       perform irrigation routine
      IF (IRrgfg == 1) THEN
         !         input demand timeseries
         IF (IRrifp >= 1) THEN
            !           timeseries provided
            IRrinp = PAd(IRrifp + IVl1)
         ELSE
            !           no demand
            IRrinp = 0.0
         END IF
      END IF

      CALL pirrig
   ELSE
      !       no irrigation demand
      IRrdem = 0.0
      RZws = 0.0
      RZwsc = 0.0
   END IF

   !     perform simulation
   IF (HWtfg == 1) THEN
      !       pwater modified for high water table conditions
      CALL pwahwt
   ELSE
      !       pwater (unmodified)
      CALL pwatrx
   END IF

END SUBROUTINE pwater


SUBROUTINE pwatrx
   USE hspf_scratch_cplpw, ONLY: &
         agwet, &
         agwetp, &
         agwi, &
         agwli, &
         agwo, &
         agws, &
         baset, &
         basetp, &
         cepe, &
         cepo, &
         ceps, &
         cepsc, &
         cepscm, &
         datim, &
         day, &
         dayfg, &
         dec, &
         deepfr, &
         delt60, &
         fsmsfg, &
         gwvs, &
         ifrdfg, &
         ifwi, &
         ifwk1, &
         ifwk2, &
         ifwli, &
         ifwo, &
         ifws, &
         igwi, &
         infexp, &
         inffac, &
         infil, &
         infild, &
         infilt, &
         intfw, &
         intfwm, &
         intgrl, &
         irc, &
         ircm, &
         irdraw, &
         irrapp, &
         kgw, &
         kvary, &
         lsno, &
         lsur, &
         lzet, &
         lzetp, &
         lzetpm, &
         lzfrac, &
         lzi, &
         lzli, &
         lzs, &
         lzsn, &
         messu, &
         mon, &
         msgfl, &
         ncanpy, &
         ndays, &
         nscols, &
         nsrows, &
         nsur, &
         nsurm, &
         nxtmon, &
         perc, &
         pero, &
         pers, &
         pet, &
         pwecnt, &
         rlzrat, &
         rparm, &
         rtopfg, &
         slsur, &
         smsfg, &
         src, &
         supy, &
         suret, &
         suri, &
         surli, &
         suro, &
         surs, &
         surss, &
         surtab, &
         taet, &
         tgws, &
         uzet, &
         uzfg, &
         uzi, &
         uzli, &
         uzra, &
         uzs, &
         uzsn, &
         vcsfg, &
         vifwfg, &
         vircfg, &
         vlefg, &
         vnnfg, &
         watdif, &
         watin
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the water budget for a pervious land segment.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: gwi, iperc, lzrat, msupy, rempet

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: calcpers

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL evapt, gwater, icept, intflw, lzone, surfac, uzone

   !     + + + HISTORY + + +
   !     5/2004  (brb) IFRDFG added to call to subr LZONE for IHM infilt redistrib method
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     simulate interception
   CALL icept(VCsfg, DAyfg, CEpscm, MOn, NXtmon, DAy, NDays, SUpy, IRrapp(1), NCanpy, CEpsc, CEps, &
         & CEpo)

   !     surface inflow is the sum of interception outflow and surface
   !     lateral inflow (if any)
   SUri = CEpo(NCanpy) + SUrli

   !     Msupy is used below and again in subroutine group surfac
   !     it includes irrigation application not subject
   !     to interception (if any)
   !     Surss is the value of surs at the start of the ivl -
   !     it is used by module section MSTLAY
   msupy = SUri + SUrs + IRrapp(2)
   SUrss = SUrs

   !     set flags which indicate whether or not there is anything to
   !     infiltrate and whether or not this is the first in a series of
   !     wet intervals

   IF (msupy > 0.0) THEN
      !       there is surface moisture supply
      IF (SMsfg == 0) THEN
         !         this is the first interval with surface moisture supply
         !         after one or more intervals with none
         FSmsfg = 1
      ELSE
         !         this is not the first wet interval
         FSmsfg = 0
      END IF
      !       there is surface moisture supply
      SMsfg = 1
   ELSE
      !       there is no surface moisture supply
      SMsfg = 0
      FSmsfg = 0
   END IF

   !     determine the current value of the lower zone storage ratio
   lzrat = LZs / LZsn

   IF (SMsfg == 1) THEN
      !       simulate behavior of water on the land surface - surface
      !       detention, infiltration, interflow input, surface outflow
      CALL surfac(lzrat, INfilt, INfexp, INffac, INfild, FSmsfg, DAyfg, VNnfg, NSurm, LSur, SLsur, &
            & VIfwfg, INtfwm, msupy, UZsn, UZs, DElt60, UZra, INtgrl, RTopfg, UZfg, MOn, &
            & NXtmon, DAy, NDays, LSno, MEssu, MSgfl, DAtim, NSrows, NScols, SUrtab, DEc, SRc, &
            & NSur, INtfw, SUrs, PWecnt(1), PWecnt(2), INfil, UZi, IFwi, SUro)

   ELSE
      !       storage on the surface and outputs from it will be zero
      SUrs = 0.0
      SUro = 0.0
      IFwi = 0.0
      INfil = 0.0
      UZi = 0.0
   END IF

   !     simulate interflow
   CALL intflw(DAyfg, VIrcfg, IRcm, MOn, NXtmon, DAy, NDays, DElt60, IFwi, IFwli, IRc, IFwk1, &
         & IFwk2, IFws, UZs, IFwo)

   !     simulate upper zone behavior
   CALL uzone(UZsn, UZi, UZli, IRrapp(3), INfilt, INffac, lzrat, UZs, PErc)

   !     collect inflows to lower zone and groundwater
   iperc = PErc + INfil + LZli

   !     simulate lower zone behavior
   CALL lzone(iperc, IRrapp(4), lzrat, IFrdfg, LZfrac, LZs, RLzrat, LZi)

   !     simulate groundwater behavior - first account for the fact that
   !     iperc doesn't include lzirr
   gwi = (iperc + IRrapp(4)) - LZi
   CALL gwater(DEepfr, gwi, KVary, DAyfg, KGw, AGwli, IRrapp(5), AGws, GWvs, IGwi, AGwi, AGwo)
   TGws = AGws

   !     simulate ET
   CALL evapt(PEt, BAsetp, UZsn, AGwetp, KVary, DAyfg, VLefg, LZetpm, MOn, NXtmon, DAy, NDays, &
         & LZsn, DElt60, RTopfg, NCanpy, AGwo, CEps, UZs, AGws, GWvs, LZetp, RParm, LZs, SUrs, &
         & rempet, TAet, BAset, CEpe, UZet, AGwet, LZet, SUret)
   TGws = AGws

   !     find total outflow
   PEro = SUro + IFwo + AGwo

   !     total input of water to the pervious land segment
   WAtin = SUpy + SUrli + UZli + IFwli + LZli + AGwli + IRrapp(6)

   !     net input of water to the pervious land segment
   WAtdif = WAtin - (PEro + IGwi + TAet + IRdraw(2))

   !     total moisture storage
   PErs = calcpers(NCanpy, CEps, SUrs, IFws, UZs, LZs, TGws)

END SUBROUTINE pwatrx


SUBROUTINE pwahwt
   USE hspf_scratch_cplpw, ONLY: &
         agwet, &
         agwetp, &
         agwi, &
         agwli, &
         agwo, &
         agws, &
         baset, &
         basetp, &
         bgws, &
         cepe, &
         cepo, &
         ceps, &
         cepsc, &
         cepscm, &
         datim, &
         day, &
         dayfg, &
         dec, &
         deepfr, &
         delt60, &
         delta, &
         fsmsfg, &
         gwel, &
         gwvs, &
         ifrdfg, &
         ifwi, &
         ifwk1, &
         ifwk2, &
         ifwli, &
         ifwo, &
         ifws, &
         ifwsc, &
         igwi, &
         infexp, &
         inffac, &
         infil, &
         infild, &
         infilt, &
         intfw, &
         intfwm, &
         intgrl, &
         irc, &
         ircm, &
         irdraw, &
         irrapp, &
         kgw, &
         kvary, &
         lelfac, &
         lelv, &
         llgws, &
         lsno, &
         lsur, &
         lzet, &
         lzetp, &
         lzetpm, &
         lzfrac, &
         lzi, &
         lzli, &
         lzs, &
         lzsn, &
         messu, &
         mon, &
         msgfl, &
         ncanpy, &
         ndays, &
         nscols, &
         nsrows, &
         nsur, &
         nsurm, &
         nxtmon, &
         pcw, &
         perc, &
         pero, &
         pers, &
         pet, &
         pgw, &
         pwecnt, &
         rlzrat, &
         rparm, &
         rtopfg, &
         selv, &
         slsur, &
         smsfg, &
         src, &
         srexp, &
         srrc, &
         supy, &
         suret, &
         suri, &
         surli, &
         suro, &
         surs, &
         surss, &
         surtab, &
         taet, &
         tgws, &
         uelfac, &
         uelv, &
         ulgws, &
         upgw, &
         uzet, &
         uzfg, &
         uzi, &
         uzli, &
         uzra, &
         uzs, &
         uzsn, &
         vcsfg, &
         vifwfg, &
         vircfg, &
         vlefg, &
         vnnfg, &
         vuzfg, &
         watdif, &
         watin
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the water budget for a pervious land segment
   !     with high water table conditions.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: agwtmp, gwel0, gwi, ifwi0, iperc, lzlim, lzrat, msupy, psur, rempet, tgws0, uzca, uzlim
   LOGICAL :: lowrgn, uprgn

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: calcpers

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL adjgwe, evaphw, gwater, icept, intfhw, lzone, surfhw, surohw, uzone

   !     + + + HISTORY + + +
   !     5/2004  (brb) IFRDFG added to call to subr LZONE for IHM infilt redistrib method
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     store initial values of ground water storage and elevation
   tgws0 = TGws
   gwel0 = GWel

   IF ((VUzfg == 1) .AND. (DAyfg == 1)) THEN
      !       recompute upper influence elevation and equiv storage
      UElv = SElv - (UElfac * UZsn + IFwsc) / UPgw
      ULgws = LLgws + (UElv - LElv) * PGw
   END IF

   !     recalculate ground water elevation, using storages, so that it does not
   !     deviate
   IF (TGws <= LLgws) THEN
      !       below lower influence level
      GWel = TGws / (PCw + PGw)
   ELSE IF (TGws <= ULgws) THEN
      !       between lower and upper influence levels
      GWel = LElv + (TGws - LLgws) / PGw
   ELSE
      !       above upper influence level
      GWel = UElv + ((TGws - ULgws) + IFws + UZs) / UPgw
   END IF

   !     adjustments to avoid jumping around influence elevations

   !     determine ground water storage thresholds for the current time step,
   !     including tolerance levels. Also determine if ground water elevation
   !     adjustments were made in the previous time step

   uprgn = .FALSE.
   lowrgn = .FALSE.

   IF (abs(GWel - gwel0) <= 0.001) THEN
      IF (tgws0 < LLgws) THEN
         !         currently below LELV
         lzlim = LLgws + DElta
      ELSE
         !         currently above LELV
         lzlim = LLgws - DElta
      END IF
      IF (tgws0 < ULgws) THEN
         !         currently below UELV
         uzlim = ULgws + DElta
      ELSE
         !         currently above UELV
         uzlim = ULgws - DElta
      END IF
      !       an adjustment for tolerance was made in a previous hour;
      !       continue comparing
   ELSE IF (gwel0 > GWel) THEN
      !         coming from above;
      !         flag to indicate that in the previous hour the
      !         ground storage water fell to a lower region, but the elevation
      !         has not been updated yet
      uprgn = .TRUE.
      uzlim = ULgws - DElta
      lzlim = LLgws - DElta
   ELSE
      !         flag to indicate that in the previous hour the
      !         ground storage water reaches an upper region, but the elevation
      !         has not been updated yet
      lowrgn = .TRUE.
      uzlim = ULgws + DElta
      lzlim = LLgws + DElta
   END IF

   !     simulate interception
   CALL icept(VCsfg, DAyfg, CEpscm, MOn, NXtmon, DAy, NDays, SUpy, IRrapp(1), NCanpy, CEpsc, CEps, &
         & CEpo)

   !     surface inflow is the sum of interception outflow and surface
   !     lateral inflow (if any)
   SUri = CEpo(NCanpy) + SUrli

   !     Msupy is used below and again in subroutine group surfac
   !     it includes irrigation application not subject
   !     to interception (if any)
   !     Surss is the value of surs at the start of the ivl -
   !     it is used by module section MSTLAY
   msupy = SUri + SUrs + IRrapp(2)
   SUrss = SUrs

   !     set flags which indicate whether or not there is anything to
   !     infiltrate and whether or not this is the first in a series of
   !     wet intervals
   IF (msupy > 0.0) THEN
      !       there is surface moisture supply
      IF (SMsfg == 0) THEN
         !         this is the first interval with surface moisture supply
         !         after one or more intervals with none
         FSmsfg = 1
      ELSE
         !         this is not the first wet interval
         FSmsfg = 0
      END IF
      !       there is surface moisture supply
      SMsfg = 1
   ELSE
      !       there is no surface moisture supply
      SMsfg = 0
      FSmsfg = 0
   END IF

   !     determine the current value of the lower zone storage ratio
   lzrat = LZs / LZsn

   IF (SMsfg == 1) THEN
      !       distribute water for infiltration and surface runoff
      !       simulate behavior of water on the land surface (except
      !       surface runoff) - detention, infiltration, interflow input
      CALL surfhw(lzrat, INfilt, INfexp, INffac, INfild, FSmsfg, DAyfg, VIfwfg, INtfwm, msupy, &
            & UZsn, UZs, UZra, INtgrl, UZfg, MOn, NXtmon, DAy, NDays, LSno, MEssu, MSgfl, &
            & DAtim, INtfw, PWecnt(1), INfil, UZi, IFwi, psur, uzca)

   ELSE
      !       storage on the surface and outputs from it will be zero
      IFwi = 0.0
      INfil = 0.0
      UZi = 0.0
      psur = 0.0
      !?!     what should uzca be in this case ? I assumed 0.0, But ?
      uzca = 0.0
   END IF
   ifwi0 = IFwi

   !     simulate interflow
   CALL intfhw(DAyfg, VIrcfg, IRcm, MOn, NXtmon, DAy, NDays, DElt60, IFwli, ULgws, LLgws, IFwsc, &
         & ifwi0, IRc, IFwk1, IFwk2, IFwi, IFws, UZs, TGws, psur, IFwo)
   !     recompute AGWS
   AGws = TGws - BGws
   !       no gw above base elevation
   IF (AGws < 0) AGws = 0.0

   !     simulate surface runoff
   CALL surohw(RTopfg, FSmsfg, DAyfg, VNnfg, MOn, NXtmon, DAy, NDays, SRrc, SRexp, NSrows, NScols, &
         & SUrtab, NSurm, LSur, SLsur, psur, DElt60, MEssu, MSgfl, LSno, PWecnt(2), NSur, DEc, &
         & SRc, SUrs, SUro)

   !     simulate upper zone behavior
   CALL uzone(UZsn, UZi, UZli, IRrapp(3), INfilt, INffac, lzrat, UZs, PErc)

   !     collect inflows to lower zone and groundwater
   iperc = PErc + INfil + LZli

   !     simulate lower zone behavior
   CALL lzone(iperc, IRrapp(4), lzrat, IFrdfg, LZfrac, LZs, RLzrat, LZi)

   !     simulate groundwater behavior - first account for the fact that
   !     iperc doesn't include lzirr
   gwi = (iperc + IRrapp(4)) - LZi
   agwtmp = TGws - BGws
   CALL gwater(DEepfr, gwi, KVary, DAyfg, KGw, AGwli, IRrapp(5), agwtmp, GWvs, IGwi, AGwi, AGwo)
   TGws = TGws + ((AGwli + AGwi + IRrapp(5)) - AGwo)
   AGws = TGws - BGws
   !       no active groundwater storage
   IF (AGws < 0.0) AGws = 0.0

   !     simulate ET
   CALL evaphw(PEt, BAsetp, UZsn, AGwetp, KVary, DAyfg, VLefg, LZetpm, MOn, NXtmon, DAy, NDays, &
         & LZsn, DElt60, ULgws, LLgws, SElv, UElv, LElv, UPgw, PGw, IFws, NCanpy, AGwo, CEps, &
         & UZs, AGws, TGws, GWvs, LZetp, RParm, LZs, SUrs, GWel, rempet, TAet, BAset, CEpe, &
         & UZet, AGwet, LZet, SUret)

   !     do adjustments of gw elevation, etc
   CALL adjgwe(DAtim, LSno, MEssu, MSgfl, PCw, PGw, UPgw, ULgws, LLgws, uzlim, lzlim, SElv, UElv, &
         & LElv, IFwsc, UZsn, uzca, LZsn, tgws0, uprgn, lowrgn, UElfac, LElfac, SUrs, IFws, &
         & UZs, LZs, AGws, TGws, GWel)

   !     find total outflow
   PEro = SUro + IFwo + AGwo

   !     total input of water to the pervious land segment
   WAtin = SUpy + SUrli + UZli + IFwli + LZli + AGwli + IRrapp(6)

   !     net input of water to the pervious land segment
   WAtdif = WAtin - (PEro + IGwi + TAet + IRdraw(2))

   !     total moisture storage
   PErs = calcpers(NCanpy, CEps, SUrs, IFws, UZs, LZs, TGws)

END SUBROUTINE pwahwt


!?! questions

!1. What about lateral inflow?  I have included it, but it wasnt easy

!2. When/how do I compute deepgwi, etc?
!   and
!   What is difference between deepgwi deepperc?

SUBROUTINE dsphwt(Imin, Imax, Ratio, Msupy, Uzsn, Uzs, Uzra, Intgrl, Uzfg, Lsno, Messu, Msgfl, &
      & Datim, Ecnt1, Infil, Uzi, Ifwi, Psur, Uzfrac)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dispose of moisture supply on the land segment.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Imin
   REAL, INTENT(IN) :: Imax
   REAL, INTENT(IN) :: Ratio
   REAL, INTENT(IN) :: Msupy
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN), DIMENSION(10) :: Uzra
   REAL, INTENT(IN), DIMENSION(10) :: Intgrl
   INTEGER, INTENT(IN) :: Uzfg
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(INOUT) :: Ecnt1
   REAL, INTENT(OUT) :: Infil
   REAL, INTENT(INOUT) :: Uzi
   REAL, INTENT(OUT) :: Ifwi
   REAL, INTENT(INOUT) :: Psur
   REAL, INTENT(INOUT) :: Uzfrac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IMIN   - ???
   !     IMAX   - ???
   !     RATIO  - ???
   !     MSUPY  - ???
   !     UZSN   - upper zone nominal storage
   !     UZS    - initial upper zone storage
   !     UZRA   - ???
   !     INTGRL - ???
   !     UZFG   - ???
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     ECNT1  - ???
   !     INFIL  - ???
   !     UZI    - ???
   !     IFWI   - ???
   !     DATIM  - date and time of day
   !     PSUR   - ???
   !     UZFRAC - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: iimax, iimin, overi, overii, pdro, pifwi, undri, undrii

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL divisn, uzinf, uzinf2

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine how much of the MSUPY falls above and below the
   !     infiltration line in the infiltration/interflow/surface runoff
   !     figure
   CALL divisn(Imin, Imax, Msupy, overi, undri)

   !     the quantity under I is infiltrated moisture
   Infil = undri
   IF (overi > 0.0) THEN
      !       there is some potential interflow inflow and maybe surface
      !       detention/outflow -- the sum of these is potential direct
      !       runoff
      pdro = overi
      !       determine how much of this potential direct runoff will
      !       be taken by the upper zone
      IF (Uzfg == 0) THEN
         CALL uzinf(pdro, Uzsn, Uzs, Uzra, Intgrl, Lsno, Messu, Msgfl, Datim, Ecnt1, Uzi)
      ELSE
         CALL uzinf2(pdro, Uzsn, Uzs, Uzi)
      END IF
      IF (Uzi > pdro) Uzi = pdro
      Uzfrac = Uzi / pdro

      !       determine how much of the msupy falls above and below the
      !       "infiltration + interflow" line in the infiltration/
      !       interflow/surface runoff figure. the prefix "ii" is used on
      !       variables associated with this line
      iimin = Imin * Ratio
      iimax = Imax * Ratio
      CALL divisn(iimin, iimax, Msupy, overii, undrii)

      !       psur is potential surface detention/runoff
      Psur = overii
      !       pifwi is potential interflow inflow
      pifwi = pdro - Psur
      IF (pifwi < 0.00002) THEN
         !         not enough potential interflow inflow to track - dump the rest
         !         into potential surface runoff
         pifwi = 0.0
         Psur = pdro
      END IF
      Ifwi = pifwi * (1.0 - Uzfrac)

      !         there will be something on or running off the surface
      !         reduce it to account for the upper zone's share
      IF (Psur > 0.0) Psur = Psur * (1.0 - Uzfrac)
   ELSE
      !       there is no potential direct runoff or contribution to the
      !       upper zone
      Psur = 0.0
      Ifwi = 0.0
      Uzi = 0.0
      !?!     what should uzfrac be in this case ? I assumed 0.0, But ?
      Uzfrac = 0.0
   END IF

END SUBROUTINE dsphwt


SUBROUTINE evaphw(Pet, Basetp, Uzsn, Agwetp, Kvary, Dayfg, Vlefg, Lzetpm, Mon, Nxtmon, Day, Ndays, &
      & Lzsn, Delt60, Ulgws, Llgws, Selv, Uelv, Lelv, Upgw, Pgw, Ifws, Ncanpy, Agwo, &
      & Ceps, Uzs, Agws, Tgws, Gwvs, Lzetp, Rparm, Lzs, Surs, Gwel, Rempet, Taet, Baset, &
      & Cepe, Uzet, Agwet, Lzet, Suret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate evapotranspiration (ET) for high water table conditions.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Pet
   REAL, INTENT(IN) :: Basetp
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Agwetp
   REAL, INTENT(IN) :: Kvary
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vlefg
   REAL, INTENT(IN), DIMENSION(12) :: Lzetpm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Lzsn
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Ulgws
   REAL, INTENT(IN) :: Llgws
   REAL, INTENT(IN) :: Selv
   REAL, INTENT(IN) :: Uelv
   REAL, INTENT(IN) :: Lelv
   REAL, INTENT(IN) :: Upgw
   REAL, INTENT(IN) :: Pgw
   REAL, INTENT(IN) :: Ifws
   INTEGER, INTENT(IN) :: Ncanpy
   REAL, INTENT(INOUT) :: Agwo
   REAL, INTENT(INOUT), DIMENSION(5) :: Ceps
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Tgws
   REAL, INTENT(INOUT) :: Gwvs
   REAL, INTENT(INOUT) :: Lzetp
   REAL, INTENT(INOUT) :: Rparm
   REAL, INTENT(INOUT) :: Lzs
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Gwel
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Baset
   REAL, INTENT(INOUT), DIMENSION(5) :: Cepe
   REAL, INTENT(INOUT) :: Uzet
   REAL, INTENT(INOUT) :: Agwet
   REAL, INTENT(INOUT) :: Lzet
   REAL, INTENT(INOUT) :: Suret

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PET    - potential evaporation
   !     BASETP - et from baseflow
   !     UZSN   - upper zone nominal storage
   !     AGWETP - et from active gw
   !     KVARY  - ???
   !     DAYFG  - flag for first day or day change
   !     VLEFG  - flag for variable lower zone et parameter
   !     LZETPM - monthly lower zone et parameter
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     LZSN   - lower zone nominal storage parameter
   !     DELT60 - simulation time interval in hours
   !     ULGWS  - ???
   !     LLGWS  - ???
   !     SELV   - ???
   !     UELV   - ???
   !     LELV   - ???
   !     UPGW   - ???
   !     PGW    - ???
   !     IFWS   - ???
   !     AGWO   - active gw outflow
   !     CEPS   - interception storage
   !     UZS    - initial upper zone storage
   !     AGWS   - active gw storage
   !     TGWS   - total gw storage above datum
   !     GWVS   - ???
   !     LZETP  - lower zone et parameter
   !     RPARM  - ???
   !     LZS    - lower zone storage
   !     SURS   - surface storage
   !     GWEL   - groundwater elevation
   !     REMPET - remaining unsatisfied pet
   !     TAET   - total actual et
   !     BASET  - et from baseflow
   !     CEPE   - et from interception storage
   !     UZET   - et from upper zone
   !     AGWET  - et from active gw
   !     LZET   - et from lower zone
   !     SURET  - et from surface storage

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL etagw, etbase, etlzon, etuzon, evicep, evsur

   !     + + + HISTORY + + +
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Taet is total actual et - inches/ivl
   Taet = 0.0
   !     Rempet is remaining potential et - inches/ivl
   Rempet = Pet
   IF (Rempet > 0.0) THEN
      !       simulate et from baseflow
      CALL etbase(Basetp, Agwo, Rempet, Taet, Baset)

      IF (Rempet > 0.0) THEN
         !         simulate evaporation from interception
         CALL evicep(Ncanpy, Ceps, Rempet, Taet, Cepe)

         IF (Rempet > 0.0) THEN
            !           simulate evaporation from surface detention
            CALL evsur(Surs, Rempet, Taet, Suret)

            IF (Rempet > 0.0) THEN
               !             simulate et from the upper zone
               CALL etuzon(Uzsn, Rempet, Uzs, Taet, Uzet)

               IF ((Rempet > 0.0) .AND. (Tgws <= Llgws)) THEN
                  !               simulate et from active groundwater -
                  !               use standard method only if the ground water is
                  !               below the lower influence level
                  CALL etagw(Agwetp, Kvary, Rempet, Tgws, Taet, Gwvs, Agwet)

                  Agws = Agws - Agwet
                  !                 below base elevation
                  IF (Agws < 0.0) Agws = 0.0
               ELSE
                  !               no gw et
                  Agwet = 0.0
               END IF
            ELSE
               !             no upper zone et
               Uzet = 0.0
               Agwet = 0.0
            END IF
         ELSE
            !           no surface et
            Suret = 0.0
            Uzet = 0.0
            Agwet = 0.0
         END IF
      ELSE
         !         no interception et
         Cepe = 0.0
         Suret = 0.0
         Uzet = 0.0
         Agwet = 0.0
      END IF
   ELSE
      !       no baseflow et
      Baset = 0.0
      Cepe = 0.0
      Suret = 0.0
      Uzet = 0.0
      Agwet = 0.0
   END IF

   !     Et from lower zone is handled here because it must be called
   !     every interval to make sure that seasonal variation in
   !     parameter LZETP and recalculation of RPARM are correctly done
   !     simulate ET from the lower zone
   !@@@
   CALL etlzon(Dayfg, Vlefg, Mon, Day, Lzetpm, Nxtmon, Ndays, Lzsn, Delt60, Lzetp, Rempet, Rparm, &
         & Lzs, Taet, Lzet)

   !     first take water from agws above lelv if gwel above lelv
   !     (also, note that only one computation of agwet is done,
   !     depending on gwel (or tgws))

   IF (Tgws > Llgws) THEN
      !       gwel above lelv
      !       first take water from tgws above lelv;
      !       The fraction of rempet that can be sought from agws is
      !       proportional to the groundwater elevation above the lower
      !       influence level;
      !       recalculate gw elevation in case something has changed
      IF (Tgws > Ulgws) THEN
         !         above upper influence level
         Gwel = Uelv + (Ifws + Uzs + Tgws - Ulgws) / Upgw
      ELSE
         !         between upper and lower influence level
         Gwel = Lelv + (Tgws - Llgws) / Pgw
      END IF

      !         cut off gw elevation at surface
      IF (Gwel > Selv) Gwel = Selv

      Agwet = Rempet * (Agwetp + ((1.0 - Agwetp) * (Gwel - Lelv) / (Selv - Lelv)))

      !       limit aet from ground water to ground water storage above
      !       lower influence level
      IF (Agwet > (Tgws - Llgws)) THEN
         !         empty storage above lower influence level
         Agwet = (Tgws - Llgws)
         Gwel = Lelv
      END IF
      Tgws = Tgws - Agwet
      Agws = Agws - Agwet
      !         groundwater has fallen below base elevation
      IF (Agws < 0.0) Agws = 0.0
      Rempet = Rempet - Agwet
      Taet = Taet + Agwet
   END IF
   !     finally, do lower zone et
   !@@@@

END SUBROUTINE evaphw


SUBROUTINE evsur(Surs, Rempet, Taet, Suret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate evaporation from surface detention storage
   !     for high water table conditions.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Suret

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SURS   - surface storage
   !     REMPET - remaining potential et
   !     TAET   - total actual et
   !     SURET  - et from surface detention storage

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Surs > 0.0) THEN
      !       there is something in surface detention storage to evaporate
      IF (Rempet > Surs) THEN
         !         evaporation from detention storage is limited
         !         by quantity available
         Suret = Surs
         Surs = 0.0
      ELSE
         !         surface detention evaporation will not exhaust storage, so
         !         empty at potential
         Suret = Rempet
         Surs = Surs - Suret
      END IF

      !       update totals
      Taet = Taet + Suret
      Rempet = Rempet - Suret
   ELSE
      !       there is no evaporation from surface detention storage
      Suret = 0.0
   END IF

END SUBROUTINE evsur


SUBROUTINE intfhw(Dayfg, Vircfg, Ircm, Mon, Nxtmon, Day, Ndays, Delt60, Ifwli, Ulgws, Llgws, &
      & Ifwsc, Ifwi0, Irc, Ifwk1, Ifwk2, Ifwi, Ifws, Uzs, Tgws, Psur, Ifwo)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate interflow in high water table conditions.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vircfg
   REAL, INTENT(IN), DIMENSION(12) :: Ircm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Ifwli
   REAL, INTENT(IN) :: Ulgws
   REAL, INTENT(IN) :: Llgws
   REAL, INTENT(IN) :: Ifwsc
   REAL, INTENT(IN) :: Ifwi0
   REAL, INTENT(INOUT) :: Irc
   REAL, INTENT(INOUT) :: Ifwk1
   REAL, INTENT(INOUT) :: Ifwk2
   REAL, INTENT(INOUT) :: Ifwi
   REAL, INTENT(INOUT) :: Ifws
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Tgws
   REAL, INTENT(INOUT) :: Psur
   REAL, INTENT(INOUT) :: Ifwo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VIRCFG - flag for variable interflow recession constant parm
   !     IRCM   - variable interflow recession constant
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     DELT60 - simulation time interval in hours
   !     IFWLI  - lateral inflow of interflow
   !     ULGWS  - active gw storage when water is at uelv
   !     LLGWS  - active gw storage when water is at lelv
   !     IFWSC  - maximum interflow storage capacity
   !     IFWI0  - initial value of interflow inflow
   !     IRC    - interflow recession constant parameter
   !     IFWK1  - ???
   !     IFWK2  - ???
   !     IFWI   - interflow inflow
   !     IFWS   - interflow storage
   !     UZS    - initial upper zone storage
   !     TGWS   - total gw storage
   !     PSUR   - ???
   !     IFWO   - interflow outflow

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: difws, dummy, ifws0, inflo, kifw, lifws, value

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      !         interflow recession constant is allowed to vary
      !         throughout the year
      !         interpolate for the daily value
      !         linearly interpolate irc between two values from the
      !         monthly array ircm(12)
      !         interflow recession constant does not vary throughout the
      !         year - irc value has been supplied by the run interpreter
      IF (Vircfg == 1) Irc = dayval(Ircm(Mon), Ircm(Nxtmon), Day, Ndays)

      !       derive parameters used in routing
      dummy = 24.0 / Delt60
      kifw = -log(Irc) / dummy
      Ifwk2 = 1.0 - exp(-kifw)
      Ifwk1 = 1.0 - (Ifwk2 / kifw)
   END IF

   !?!   what is the "slight difference with hspf"?
   ifws0 = Ifws
   IF ((Tgws > Llgws) .AND. (Tgws <= Ulgws) .AND. (ifws0 > Ifwsc)) THEN
      !       check that agws has not reached ifws
      !       ifws below uelv is:
      lifws = ifws0 - Ifwsc
      !       total gravity porosity available there is ulgws-llgws
      IF ((lifws + Tgws) > Ulgws) THEN
         !         transfer ifws to agws
         difws = lifws + Tgws - Ulgws
         Ifws = Ifws - difws
         ifws0 = Ifws
         Tgws = Tgws + difws
      END IF
   END IF

   inflo = Ifwi + Ifwli
   value = inflo + Ifws
   !     check if gw is above upper influence level
   IF (Tgws > Ulgws) THEN
      !       above upper zone influence level
      !       make sure ifws does not exceed ifwsc
      IF (ifws0 < Ifwsc) THEN
         Ifwo = Ifwk2 * Ifws + Ifwk1 * (inflo)
         Ifws = ifws0 + inflo - Ifwo
         IF (Ifws > Ifwsc) THEN
            Ifwo = Ifwk2 * (Ifwsc)
            Ifws = Ifwsc
            Ifwi = Ifwsc - ifws0 + Ifwo
            Psur = Psur + (Ifwi0 + Ifwli - Ifwi)
            IF (Psur < 0.0) Psur = 0.0
         END IF
      ELSE
         Ifwo = Ifwk2 * (ifws0)
         Ifws = ifws0 - Ifwo
         Ifwi = 0.0
         Psur = Psur + Ifwi0 + Ifwli
      END IF
      !       gw is below upper influence level
   ELSE IF (value > 0.00002) THEN
      !         there is something worth routing
      Ifwo = Ifwk2 * Ifws + Ifwk1 * (inflo)
      Ifws = ifws0 + Ifwi + Ifwli - Ifwo
   ELSE
      !         nothing worth routing-dump back to uzs
      Ifwo = 0.0
      Ifws = 0.0
      Uzs = Uzs + value
   END IF

END SUBROUTINE intfhw


SUBROUTINE surfhw(Lzrat, Infilt, Infexp, Inffac, Infild, Fsmsfg, Dayfg, Vifwfg, Intfwm, Msupy, &
      & Uzsn, Uzs, Uzra, Intgrl, Uzfg, Mon, Nxtmon, Day, Ndays, Lsno, Messu, Msgfl, &
      & Datim, Intfw, Ecnt1, Infil, Uzi, Ifwi, Psur, Uzfrac)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Distribute the water available for infiltration and runoff -
   !     units of fluxes are in./ivl

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Lzrat
   REAL, INTENT(IN) :: Infilt
   REAL, INTENT(IN) :: Infexp
   REAL, INTENT(IN) :: Inffac
   REAL, INTENT(IN) :: Infild
   INTEGER, INTENT(IN) :: Fsmsfg
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vifwfg
   REAL, INTENT(IN), DIMENSION(12) :: Intfwm
   REAL, INTENT(IN) :: Msupy
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN), DIMENSION(10) :: Uzra
   REAL, INTENT(IN), DIMENSION(10) :: Intgrl
   INTEGER, INTENT(IN) :: Uzfg
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(INOUT) :: Intfw
   INTEGER, INTENT(INOUT) :: Ecnt1
   REAL, INTENT(OUT) :: Infil
   REAL, INTENT(INOUT) :: Uzi
   REAL, INTENT(OUT) :: Ifwi
   REAL, INTENT(INOUT) :: Psur
   REAL, INTENT(INOUT) :: Uzfrac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LZRAT  - ???
   !     INFILT - infiltration rate parameter
   !     INFEXP - ???
   !     INFFAC - infiltration adjustment factor
   !     INFILD - ???
   !     FSMSFG - ???
   !     DAYFG  - flag for first day or day change
   !     VIFWFG - ???
   !     INTFWM - ???
   !     MSUPY  - ???
   !     UZSN   - upper zone nominal storage
   !     UZS    - initial upper zone storage
   !     UZRA   - ???
   !     INTGRL - ???
   !     UZFG   - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     INTFW  - ???
   !     ECNT1  - ???
   !     INFIL  - computed infiltration
   !     UZI    - upper zone inflow
   !     IFWI   - interflow inflow
   !     DATIM  - date and time of day
   !     PSUR   - ???
   !     UZFRAC - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ibar, imax, imin, ratio

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dsphwt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Establish locations of sloping lines on infiltration/inflow/sur
   !     runoff figure.  Prefix "I" refers to "infiltration" line
   !     Ibar is the mean infiltration capacity over the segment
   !     internal units of INFILT are inches/ivl
   ibar = Infilt / (Lzrat**Infexp)

   !       adjust ibar to account for frozen ground
   IF (Inffac < 1.0) ibar = ibar * Inffac

   !     find the maximum and minimum infiltration capacities
   imax = ibar * Infild
   !     Infild is an input parameter - ratio of maximum to mean
   !     infiltration capacity
   imin = ibar - (imax - ibar)

   IF (Fsmsfg == 1 .OR. Dayfg == 1) THEN
      !       it is time to recompute any varying parameters
      !         interflow parmeters are allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate intfw between two values from the
      !         monthly array intfwm(12)
      !         interflow parameter does not vary throughout the year.
      !         intfw value has been supplied by the run interpreter
      IF (Vifwfg == 1) Intfw = dayval(Intfwm(Mon), Intfwm(Nxtmon), Day, Ndays)
   END IF

   !     Ratio is the ratio of the ordinates of the "infiltration +
   !     interflow" line to those of the "infiltration" line
   ratio = Intfw * (2.0**Lzrat)
   IF (ratio <= 1.0) ratio = 1.0001

   !     determine what happens to the moisture supply
   CALL dsphwt(imin, imax, ratio, Msupy, Uzsn, Uzs, Uzra, Intgrl, Uzfg, Lsno, Messu, Msgfl, Datim, &
         & Ecnt1, Infil, Uzi, Ifwi, Psur, Uzfrac)

END SUBROUTINE surfhw


SUBROUTINE surohw(Rtopfg, Fsmsfg, Dayfg, Vnnfg, Mon, Nxtmon, Day, Ndays, Srrc, Srexp, Nsrows, &
      & Nscols, Surtab, Nsurm, Lsur, Slsur, Psur, Delt60, Messu, Msgfl, Lsno, Ecnt2, &
      & Nsur, Dec, Src, Surs, Suro)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate surface runoff in high water table conditions.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rtopfg
   INTEGER, INTENT(IN) :: Fsmsfg
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vnnfg
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Srrc
   REAL, INTENT(IN) :: Srexp
   INTEGER, INTENT(IN) :: Nsrows
   INTEGER, INTENT(IN) :: Nscols
   REAL, INTENT(IN), DIMENSION(100) :: Surtab
   REAL, INTENT(IN), DIMENSION(12) :: Nsurm
   REAL, INTENT(IN) :: Lsur
   REAL, INTENT(IN) :: Slsur
   REAL, INTENT(IN) :: Psur
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(INOUT) :: Ecnt2
   REAL, INTENT(INOUT) :: Nsur
   REAL, INTENT(INOUT) :: Dec
   REAL, INTENT(INOUT) :: Src
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Suro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RTOPFG - surface routinge option flag
   !     FSMSFG - flag indicating if interval is first with surface
   !              moisture supply after one or more intervals with none
   !     DAYFG  - flag for first day or day change
   !     VNNFG  - flag for variable interflow recession constant parm
   !     NSURM  - variable interflow recession constant
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     MESSU  - ???
   !     MSGFL  - ???
   !     LSNO   - ???
   !     DELT60 - simulation time interval in hours
   !     ECNT2  - ???
   !     SRRC   - ???
   !     SREXP  - ???
   !     NSUR   - ???
   !     LSUR   - ???
   !     SLSUR  - ???
   !     SURS   - ???
   !     SURO   - ???
   !     PSUR   - ???
   !     DEC    - ???
   !     SRC    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ksrrc

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL proute, suroft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     user can choose one of original methods or the new
   !     power function method; we may put power function in
   !     proute at a later time, but for now, leave it as a
   !     stand-alone method
   IF (Rtopfg == 2) THEN
      !       power function method
      !?!is this correct (should surs=psur), and if so, should next option be same?
      Surs = Psur
      ksrrc = -log(Srrc) * Delt60 / 24.0
      Suro = (Surs**(Srexp)) * (1.0 - exp(-ksrrc))
      Surs = Surs - Suro
   ELSE IF (Rtopfg == 3) THEN
      !       ftable method
      Surs = Psur
      CALL suroft(Nsrows, Nscols, Surtab, Surs, Suro)
   ELSE
      !       use one of original methods
      IF ((Fsmsfg == 1) .OR. (Dayfg == 1)) THEN
         !         it is time to recompute any varying parameters
         !           mannings n is allowed to vary throughout the year
         !           interpolate for the daily value
         !           linearly interpolate nsur between two values from the
         !           monthly array nsurm(12)
         !           mannings n does not vary throughout the year.
         !           nsur value has been supplied by the run interpreter
         IF (Vnnfg == 1) Nsur = dayval(Nsurm(Mon), Nsurm(Nxtmon), Day, Ndays)

         !         calculate parameters for routing surface runoff
         Dec = 0.00982 * (Nsur * Lsur / sqrt(Slsur))**0.6
         Src = 1020.0 * (sqrt(Slsur) / (Nsur * Lsur))
      END IF

      CALL proute(Psur, Rtopfg, Delt60, Dec, Src, Messu, Msgfl, Lsno, Surs, Ecnt2, Suro)
   END IF

END SUBROUTINE surohw


SUBROUTINE suroft(Nsrows, Nscols, Surtab, Surs, Suro)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute surface runoff using ftable method.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nsrows
   INTEGER, INTENT(IN) :: Nscols
   REAL, INTENT(IN), DIMENSION(100) :: Surtab
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Suro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NSROWS - number of rows in ftable
   !     NSCOLS - number of columns in ftable
   !     SURTAB - ftable stored as an array
   !     SURS   - ???
   !     SURO   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dep1, dep2, frac1, frac2, sfrac
   INTEGER :: frcptr, i, j, rowptr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize row pointer
   rowptr = 1

   !     begin do-until loop to find row in ftable
   DO i = 1, Nsrows
      j = Nscols * (i - 1) + 1
      !         found row
      IF (Surs >= Surtab(j)) rowptr = i
   END DO

   frcptr = Nscols * (rowptr - 1) + 1

   IF (rowptr == Nsrows) THEN
      !       past top of table - use last row
      sfrac = Surtab(frcptr + 1)
   ELSE
      !       interpolate between two rows
      dep1 = Surtab(frcptr)
      frac1 = Surtab(frcptr + 1)
      dep2 = Surtab(frcptr + Nscols)
      frac2 = Surtab(frcptr + Nscols + 1)

      sfrac = frac1 + (frac2 - frac1) * ((Surs - dep1) / (dep2 - dep1))
   END IF

   IF (sfrac >= 1.0) THEN
      !       all runs off
      Suro = Surs
      Surs = 0.0
   ELSE
      Suro = sfrac * Surs
      Surs = Surs - Suro
   END IF

END SUBROUTINE suroft


SUBROUTINE adjgwe(Datim, Lsno, Messu, Msgfl, Pcw, Pgw, Upgw, Ulgws, Llgws, Uzlim, Lzlim, Selv, &
      & Uelv, Lelv, Ifwsc, Uzsn, Uzca, Lzsn, Tgws0, Uprgn, Lowrgn, Uelfac, Lelfac, Surs, &
      & Ifws, Uzs, Lzs, Agws, Tgws, Gwel)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Adjust gw elevation based on updated storages, etc.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   REAL, INTENT(IN) :: Pcw
   REAL, INTENT(IN) :: Pgw
   REAL, INTENT(IN) :: Upgw
   REAL, INTENT(IN) :: Ulgws
   REAL, INTENT(IN) :: Llgws
   REAL, INTENT(IN) :: Uzlim
   REAL, INTENT(IN) :: Lzlim
   REAL, INTENT(IN) :: Selv
   REAL, INTENT(IN) :: Uelv
   REAL, INTENT(IN) :: Lelv
   REAL, INTENT(IN) :: Ifwsc
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzca
   REAL, INTENT(IN) :: Lzsn
   REAL, INTENT(IN) :: Tgws0
   LOGICAL, INTENT(IN) :: Uprgn
   LOGICAL, INTENT(IN) :: Lowrgn
   REAL, INTENT(IN) :: Uelfac
   REAL, INTENT(IN) :: Lelfac
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Ifws
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Lzs
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Tgws
   REAL, INTENT(OUT) :: Gwel

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PCW    - ???
   !     PGW    - ???
   !     UPGW   - ???
   !     ULGWS  - ???
   !     LLGWS  - ???
   !     UZLIM  - ???
   !     LZLIM  - ???
   !     SELV   - ???
   !     UELV   - ???
   !     LELV   - ???
   !     IFWSC  - ???
   !     UZSN   - ???
   !     UZCA   - ???
   !     LZSN   - ???
   !     TGWS0  - ???
   !     UPRGN  - ???
   !     LOWRGN - ???
   !     UELFAC - ???
   !     LELFAC - ???
   !     SURS   - ???
   !     IFWS   - ???
   !     UZS    - ???
   !     LZS    - ???
   !     AGWS   - ???
   !     TGWS   - ???
   !     GWEL   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dgws, dgwsx, difws, dlzs, dsus, duzs, gwfrac, nwagws, nwgwel, nwlzs, nwtgws, slice, &
         & upper
   INTEGER :: donefg, ecnt, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, omstr, uzgwdr, uzgwrs

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 303

   nwlzs = Lzs
   nwagws = Agws
   nwtgws = Tgws

   IF (Tgws <= Lzlim) THEN
      !       below lower zone influence; all the storages are as calculated}
      Gwel = Tgws / (Pcw + Pgw)
      !       interaction between saturated and unsaturated zones
   ELSE IF (Tgws < Ulgws) THEN
      !         between lelv and uelv
      !         Determine the change in agws that should be re-distributed:
      !         if agws was below influence level at the beginning of the
      !         interval, then only the portion of the increment above llgws
      !         should be re-distributed
      IF (Tgws0 <= Llgws) THEN
         !           rising gw level crossed over lelv in this time step:
         !           redistribute with lzs
         !           the portion to be redistributed with lzs is:
         dgws = nwtgws - Llgws
         dlzs = (1.0 - nwlzs / (Lelfac * Lzsn)) * Pcw * (nwtgws - Tgws0)
         Lzs = nwlzs + dlzs
         !           there are no changes in interflow or uzs
         difws = 0.0
         duzs = 0.0
         Agws = nwagws - dlzs
         Tgws = nwtgws - dlzs
         Gwel = Lelv + (Tgws - Llgws) / Pgw
      ELSE IF (Tgws0 > Ulgws) THEN
         !           dropping gw level fell below uelv in this time step:
         !           part of the original change should come from ifws and uzs
         !           negative change
         dgws = Ulgws - Tgws0
         CALL uzgwdr(dgws, Ifwsc, Upgw, Uzca, Uzsn, Uelfac, Uzs, Ifws, Agws, Tgws)

         !           check tolerance to see if gelev should jump to lower region
         IF (Tgws < Uzlim) THEN
            !             dropped to lower region
            Gwel = Lelv + (Tgws - Llgws) / Pgw
         ELSE
            !             stayed in upper region
            Gwel = Uelv + (Ifws + Uzs) / Upgw
         END IF
      ELSE
         !           No change of region in this time step, gw storage was and
         !           remains between lelv and uelv
         !           However, there may be a pending change;
         dlzs = (1.0 - nwlzs / (Lelfac * Lzsn)) * Pcw * (nwtgws - Tgws0)
         !             cohesion water cannot percolate
         IF (dlzs < 0.0) dlzs = 0.0
         Lzs = nwlzs + dlzs
         Agws = nwagws - dlzs
         Tgws = nwtgws - dlzs
         IF (Uprgn .AND. (Tgws > Uzlim)) THEN
            !             gelev is still above uelv
            Gwel = Uelv + (Ifws + Uzs) / Upgw
         ELSE IF (Lowrgn .AND. (Tgws < Lzlim)) THEN
            Gwel = Tgws / (Pcw + Pgw)
         ELSE
            Gwel = Lelv + (Tgws - Llgws) / Pgw
         END IF
      END IF
   ELSE
      !         agws > ulgws :  ground water above upper influence level
      !         distribute changes between all storages;
      dlzs = (1.0 - nwlzs / (Lelfac * Lzsn)) * Pcw * (nwtgws - Tgws0)
      IF (dlzs < 0) dlzs = 0.0
      Lzs = nwlzs + dlzs
      Agws = nwagws - dlzs
      Tgws = nwtgws - dlzs
      IF (Tgws < Uzlim) THEN
         !           addition to gw was really not enough to cross uelv
         !           it went to lzs; no changes in uzs or ifws
         Gwel = Lelv + (Tgws - Llgws) / Pgw
         dgws = 0.0
      ELSE
         !           still in region 3
         dsus = 0.0
         IF (Tgws0 < Ulgws) THEN
            !             rising gw crossed upper influence level in this time step;
            !             portion of change in agws that should be distributed is:
            dgws = Tgws - Ulgws
         ELSE
            !             no change of region in this time step;
            !             However, there may be a pending change
            !             lzs was taken care of
            dgws = Tgws - Tgws0
         END IF
         nwgwel = Uelv + (Ifws + Uzs + (Tgws - Ulgws)) / Upgw

         upper = Uzs + Ifws
         slice = Tgws - Ulgws
         IF (upper <= slice) THEN
            gwfrac = 1.0
         ELSE
            gwfrac = (Tgws - Ulgws) / (Uzs + Ifws)
         END IF
         donefg = 0
         IF (dgws > 0.0) THEN
            !             first determine if gw has reached the land surface: in
            !             this case, part should be assigned to surs
            IF ((Uzs + Ifws + (Tgws - Ulgws)) >= (Uelfac * Uzsn + Ifwsc)) THEN
               dsus = (Uzs + Ifws + (Tgws - Ulgws)) - (Uelfac * Uzsn + Ifwsc)
               Surs = Surs + dsus
               IF (dsus > dgws) THEN
                  !                 transfer to surface storage was larger than
                  !                 original increase in ground water, because
                  !                 uzs, ifws and tgws were so large; take the water
                  !                 out of ifws and uzs and tgws according to how
                  !                 full they are. tgws cannot fall below uzinfl.
                  dgws = dgws - dsus
                  CALL uzgwdr(dgws, Ifwsc, Upgw, Uzca, Uzsn, Uelfac, Uzs, Ifws, Agws, Tgws)
                  Agws = Agws - dsus
                  Tgws = Tgws - dsus
                  IF ((Tgws - Ulgws) < 0.001) THEN
                     !                    WRITE (99,*)'AVOID CHANGE OF REGION'
                     duzs = Tgws - (Ulgws + 0.001)
                     !                   algebraically, duzs must be negative
                     !                   so agws goes up, and ifws and uzs go down

                     !                   algebraically, the first following line is same as
                     !                   tgws= tgws- duzs, parallel to agws line just after

                     Tgws = Ulgws + 0.001
                     Agws = Agws - duzs
                     difws = duzs * (Uzca)
                     !                     don't force ifws negative
                     IF (abs(difws) >= Ifws) difws = -Ifws
                     Ifws = Ifws + difws
                     duzs = duzs - difws
                     IF (abs(duzs) >= Uzs) THEN
                        !                     don't force uzs negative
                        duzs = duzs + Uzs
                        Uzs = 0.0
                        IF (abs(duzs) >= Ifws) THEN
                           !                       take all of ifws and rest from gw
                           duzs = duzs + Ifws
                           Ifws = 0.0
                           Tgws = Tgws + duzs
                           Agws = Agws + duzs
                        ELSE
                           !                       take from ifws only
                           Ifws = Ifws + duzs
                           !                        WRITE(99,*)' avoid negative uzs'
                        END IF
                     ELSE
                        !                     just take out of upper zone
                        Uzs = Uzs + duzs
                     END IF
                     IF ((Uzs < 0.0) .OR. (Ifws < 0.0)) THEN
                        !                     error - program bug - negative uzs or ifws
                        CALL omstd(Datim)
                        CALL omsti(Lsno)
                        CALL omstr(Uzs)
                        CALL omstr(Ifws)
                        sgrp = 21
                        CALL omsg(Messu, Msgfl, sclu, sgrp, ecnt)
                        !                     WRITE (99,*)'ERROR, UZS OR IFWS < 0'
                     END IF
                  END IF
                  donefg = 1
               END IF
               IF (donefg == 0) THEN
                  !                 this is unreachable
                  dgws = dgws - dsus
                  nwgwel = Selv
               END IF
            END IF
            IF (donefg == 0) THEN
               !               else
               dgwsx = dgws * gwfrac
               CALL uzgwrs(dgwsx, Ifwsc, Upgw, Uzca, Uzsn, Uelfac, Uzs, Ifws, Agws, Tgws)
               Agws = Agws - dsus
               Tgws = Tgws - dsus
            END IF
         ELSE IF (dgws < 0.0) THEN
            !             gw falling
            dgwsx = dgws * (1.0 - gwfrac)
            CALL uzgwdr(dgwsx, Ifwsc, Upgw, Uzca, Uzsn, Uelfac, Uzs, Ifws, Agws, Tgws)
         END IF

         nwgwel = Uelv + (Ifws + Uzs + (Tgws - Ulgws)) / Upgw

         IF ((nwgwel - Selv) > 0.0001) THEN
            !             excess agws should go to surface storage
            dgws = Tgws - (Ifwsc + Uelfac * Uzsn) + (Ifws + Uzs - Ulgws)
            IF (abs(dgws) > 0.0001) THEN
               !                WRITE (99,*)'still excess water, DGWS:',DGWS
               Agws = Agws - dgws
               Tgws = Tgws - dgws
               Surs = Surs + dgws
               Gwel = Selv
            END IF
         ELSE
            Gwel = nwgwel
         END IF
      END IF
   END IF

END SUBROUTINE adjgwe


SUBROUTINE uzgwdr(Dgws, Ifwsc, Upgw, Uzca, Uzsn, Uelfac, Uzs, Ifws, Agws, Tgws)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Distribute a negative change in agws between uzs, ifws and agws.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Dgws
   REAL, INTENT(IN) :: Ifwsc
   REAL, INTENT(IN) :: Upgw
   REAL, INTENT(IN) :: Uzca
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uelfac
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Ifws
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Tgws

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DGWS   - ???
   !     IFWSC  - ???
   !     UPGW   - ???
   !     UZCA   - ???
   !     UZSN   - ???
   !     UELFAC - ???
   !     UZS    - ???
   !     IFWS   - ???
   !     AGWS   - ???
   !     TGWS   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: difws, duzs

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     reduction in uzs and ifws should be proportional to how
   !     saturated they are
   duzs = (Uzs + Ifws) / (Uelfac * Uzsn + Ifwsc) * Upgw * Dgws
   !     reduction in uzs should be inversely proportional to its capacity
   difws = duzs * Uzca
   IF (Ifws > 0.0) THEN
      Ifws = Ifws + difws
      IF (Ifws < 0.0) THEN
         difws = difws - Ifws
         Ifws = 0.0
      END IF
   ELSE
      difws = 0.0
   END IF
   duzs = duzs - difws
   Uzs = Uzs + duzs
   IF (Uzs < 0.0) THEN
      !       uzs cannot go negative
      duzs = -Uzs
      Uzs = 0.0
   END IF
   Agws = Agws - duzs - difws
   Tgws = Tgws - duzs - difws

END SUBROUTINE uzgwdr


SUBROUTINE uzgwrs(Dgws, Ifwsc, Upgw, Uzca, Uzsn, Uelfac, Uzs, Ifws, Agws, Tgws)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Distribute increase in agws between uzs and ifws.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Dgws
   REAL, INTENT(IN) :: Ifwsc
   REAL, INTENT(IN) :: Upgw
   REAL, INTENT(IN) :: Uzca
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uelfac
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Ifws
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Tgws

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DGWS   - ???
   !     IFWSC  - ???
   !     UPGW   - ???
   !     UZCA   - ???
   !     UZSN   - ???
   !     UELFAC - ???
   !     UZS    - ???
   !     IFWS   - ???
   !     AGWS   - ???
   !     TGWS   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: difws, duzs

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   duzs = (1.0 - (Uzs + Ifws) / (Uelfac * Uzsn + Ifwsc)) * Upgw * Dgws
   difws = duzs * (1.0 - Uzca)
   IF (Ifws < Ifwsc) THEN
      !       add water to interflow storage
      Ifws = Ifws + difws
      IF (Ifws > Ifwsc) THEN
         !         excess overflows to active groundwater
         !thj          DIFWS= IFWS- IFWSC
         difws = difws - (Ifws - Ifwsc)
         Ifws = Ifwsc
      END IF
   ELSE
      !       water cannot be added to ifws
      difws = 0.0
   END IF
   duzs = duzs - difws
   Uzs = Uzs + duzs
   Agws = Agws - duzs - difws
   Tgws = Tgws - duzs - difws

END SUBROUTINE uzgwrs


SUBROUTINE dispos(Imin, Imax, Ratio, Msupy, Uzsn, Uzs, Delt60, Dec, Src, Uzra, Intgrl, Rtopfg, &
      & Uzfg, Lsno, Messu, Msgfl, Datim, Nsrows, Nscols, Surtab, Surs, Ecnt1, Ecnt2, &
      & Infil, Uzi, Ifwi, Suro)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dispose of moisture supply on either an individual block of
   !     the land segment or on an entire land segment.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Imin
   REAL, INTENT(IN) :: Imax
   REAL, INTENT(IN) :: Ratio
   REAL, INTENT(IN) :: Msupy
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Dec
   REAL, INTENT(IN) :: Src
   REAL, INTENT(IN), DIMENSION(10) :: Uzra
   REAL, INTENT(IN), DIMENSION(10) :: Intgrl
   INTEGER, INTENT(IN) :: Rtopfg
   INTEGER, INTENT(IN) :: Uzfg
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Nsrows
   INTEGER, INTENT(IN) :: Nscols
   REAL, INTENT(IN), DIMENSION(100) :: Surtab
   REAL, INTENT(INOUT) :: Surs
   INTEGER, INTENT(INOUT) :: Ecnt1
   INTEGER, INTENT(INOUT) :: Ecnt2
   REAL, INTENT(OUT) :: Infil
   REAL, INTENT(INOUT) :: Uzi
   REAL, INTENT(OUT) :: Ifwi
   REAL, INTENT(INOUT) :: Suro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IMIN   - ???
   !     IMAX   - ???
   !     RATIO  - ???
   !     MSUPY  - ???
   !     UZSN   - upper zone nominal storage
   !     UZS    - initial upper zone storage
   !     DELT60 - simulation time interval in hours
   !     DEC    - ???
   !     SRC    - ???
   !     UZRA   - ???
   !     INTGRL - ???
   !     RTOPFG - ???
   !     UZFG   - ???
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     DATIM  - date and time of day
   !     NSROWS - number of rows in ftable
   !     NSCOLS - number of columns in ftable
   !     SURTAB - ftable stored as an array
   !     SURS   - ???
   !     ECNT1  - ???
   !     ECNT2  - ???
   !     INFIL  - ???
   !     UZI    - ???
   !     IFWI   - ???
   !     SURO   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: iimax, iimin, overi, overii, pdro, pifwi, psur, undri, undrii, uzfrac

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL divisn, proute, suroft, uzinf, uzinf2

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine how much of the MSUPY falls above and below the
   !     infiltration line in the infiltration/interflow/surface runoff
   !     figure
   CALL divisn(Imin, Imax, Msupy, overi, undri)

   !     the quantity under I is infiltrated moisture
   Infil = undri
   IF (overi > 0.0) THEN
      !       there is some potential interflow inflow and maybe surface
      !       detention/outflow -- the sum of these is potential direct
      !       runoff
      pdro = overi
      !       determine how much of this potential direct runoff will
      !       be taken by the upper zone
      IF (Uzfg == 0) THEN
         CALL uzinf(pdro, Uzsn, Uzs, Uzra, Intgrl, Lsno, Messu, Msgfl, Datim, Ecnt1, Uzi)
      ELSE
         CALL uzinf2(pdro, Uzsn, Uzs, Uzi)
      END IF
      IF (Uzi > pdro) Uzi = pdro
      uzfrac = Uzi / pdro

      !       determine how much of the msupy falls above and below the
      !       "infiltration + interflow" line in the infiltration/
      !       interflow/surface runoff figure. the prefix "ii" is used on
      !       variables associated with this line
      iimin = Imin * Ratio
      iimax = Imax * Ratio
      CALL divisn(iimin, iimax, Msupy, overii, undrii)

      !       psur is potential surface detention/runoff
      psur = overii
      !       pifwi is potential interflow inflow
      pifwi = pdro - psur
      IF (pifwi < 0.00002) THEN
         !         not enough potential interflow inflow to track - dump the rest
         !         into potential surface runoff
         pifwi = 0.0
         psur = pdro
      END IF
      Ifwi = pifwi * (1.0 - uzfrac)

      IF (psur > 0.0) THEN
         !         there will be something on or running off the surface
         !         reduce it to account for the upper zone's share
         psur = psur * (1.0 - uzfrac)

         IF (Rtopfg == 3) THEN
            !           ftable method
            Surs = psur
            CALL suroft(Nsrows, Nscols, Surtab, Surs, Suro)
         ELSE
            !           determine how much of this potential surface detention/
            !           outflow will run off in this time interval
            CALL proute(psur, Rtopfg, Delt60, Dec, Src, Messu, Msgfl, Lsno, Surs, Ecnt2, Suro)
         END IF
      ELSE
         !         there is nothing to store on the surface or to run off
         Surs = 0.0
         Suro = 0.0
      END IF
   ELSE
      !       there is no potential direct runoff or contribution to the
      !       upper zone
      Surs = 0.0
      Suro = 0.0
      Ifwi = 0.0
      Uzi = 0.0
   END IF

END SUBROUTINE dispos


SUBROUTINE divisn(Min, Max, Msupy, Over, Under)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the divisions of the quantities of the moisture supply
   !     above and below the "infiltration" line or the "infiltration +
   !     interflow" line in the infiltration/interflow/surface runoff
   !     figure.  This routine is used either to simulate the behavior of
   !     an individual block of the land segment or the entire land
   !     segment.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Min
   REAL, INTENT(IN) :: Max
   REAL, INTENT(IN) :: Msupy
   REAL, INTENT(INOUT) :: Over
   REAL, INTENT(INOUT) :: Under

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MIN    - ???
   !     MAX    - ???
   !     MSUPY  - ???
   !     OVER   - ???
   !     UNDER  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Msupy <= Min) THEN
      !       msupy line is entirely below other line
      Under = Msupy
      Over = 0.0
   ELSE IF (Msupy > Max) THEN
      !         msupy line is entirely above other line
      Under = (Min + Max) * 0.5
      Over = Msupy - Under
   ELSE
      !         msupy line crosses the other line
      Over = ((Msupy - Min)**2) * 0.5 / (Max - Min)
      Under = Msupy - Over
   END IF

END SUBROUTINE divisn


SUBROUTINE etagw(Agwetp, Kvary, Rempet, Agws, Taet, Gwvs, Agwet)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate ET from active groundwater storage.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Agwetp
   REAL, INTENT(IN) :: Kvary
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Gwvs
   REAL, INTENT(INOUT) :: Agwet

   !  + + + ARGUMENT DEFINITIONS + + +
   !     AGWETP - ???
   !     KVARY  - ???
   !     REMPET - ???
   !     AGWS   - ???
   !     TAET   - ???
   !     GWVS   - ???
   !     AGWET  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: gwpet

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Agwetp is the input parameter governing et from active groundwater
   IF (Agwetp > 0.0) THEN
      !       there is et from groundwater
      !       determine remaining capacity
      gwpet = Rempet * Agwetp

      IF (gwpet > Agws) THEN
         !         groundwater et is limited by quantity available
         Agwet = Agws
         Agws = 0.0
      ELSE
         !         groundwater et will not exhaust storage, so empty at
         !         potential
         Agwet = gwpet
         Agws = Agws - Agwet
      END IF

      !       update variables
      IF ((abs(Kvary)) > 0.0) THEN
         !         update variable storage
         Gwvs = Gwvs - Agwet

         !         This is a check added to version 12 to ensure that GWVS
         !         does not become negative due to evaporation.  However, in earlier
         !         versions, when this check was not present, GWVS sometimes
         !         strayed just below zero without causing noticeable problems.
         !         In order to avoid changing existing results, a small tolerance
         !         is allowed.  If this code receives extensive revamping where
         !         small changes in results are expected, the tolerance should
         !         be removed.  A similar tolerance is found in subroutine GWATER.

         IF (Gwvs < -0.02) THEN
            !           no remaining wedge storage
            !            write (99,*) 'ETAGW: reset GWVS from',GWVS,' to zero'
            !            GWVS= 0.0
         END IF
      END IF
      Taet = Taet + Agwet
      Rempet = Rempet - Agwet
   ELSE
      !       there is no et from groundwater
      Agwet = 0.0
   END IF

END SUBROUTINE etagw


SUBROUTINE etbase(Basetp, Agwo, Rempet, Taet, Baset)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate ET from baseflow.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Basetp
   REAL, INTENT(INOUT) :: Agwo
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Baset

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BASETP - ???
   !     AGWO   - ???
   !     REMPET - ???
   !     TAET   - ???
   !     BASET  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: baspet

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Basetp > 0.0) THEN
      !       there is et from baseflow
      baspet = Basetp * Rempet
      IF (baspet > Agwo) THEN
         !         baseflow et is limited by quantity available
         Baset = Agwo
         Agwo = 0.0
      ELSE
         !         baseflow et will not exhaust storage, so empty at potential
         Baset = baspet
         Agwo = Agwo - Baset
      END IF

      !       update totals
      Taet = Taet + Baset
      Rempet = Rempet - Baset
   ELSE
      !       no et from baseflow
      Baset = 0.0
   END IF

END SUBROUTINE etbase


SUBROUTINE etlzon(Dayfg, Vlefg, Mon, Day, Lzetpm, Nxtmon, Ndays, Lzsn, Delt60, Lzetp, Rempet, &
      & Rparm, Lzs, Taet, Lzet)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate ET from the lower zone.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vlefg
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   REAL, INTENT(IN), DIMENSION(12) :: Lzetpm
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Lzsn
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(INOUT) :: Lzetp
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Rparm
   REAL, INTENT(INOUT) :: Lzs
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Lzet

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VLEFG  - ???
   !     MON    - calendar month
   !     DAY    - day of month
   !     LZETPM - ???
   !     NXTMON - next calendar month
   !     NDAYS  - no. of days in this month
   !     LZSN   - ???
   !     DELT60 - simulation time interval in hours
   !     LZETP  - ???
   !     REMPET - ???
   !     RPARM  - ???
   !     LZS    - ???
   !     TAET   - ???
   !     LZET   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, SAVE :: lzrat

   !  + + + LOCAL VARIABLES + + +
   REAL :: lzpet

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +
   !THJ      INTRINSIC  ABS

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     2002  THJ added optional LZET method for IHM; selected with VLEFG = 2,3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      !THJ-IHM begin change
      !THJ-IHM end change
      !         lower zone et parameter is allowed to vary throughout the
      !         year
      !         interpolate for the daily value
      !         linearly interpolate lzetp between two values from the
      !         monthly array lzetpm(12)
      !         lower zone et parameter does not vary throughout the year.
      !         lzetp value has been supplied by the run interpreter
      IF ((Vlefg == 1) .OR. (Vlefg == 3)) Lzetp = dayval(Lzetpm(Mon), Lzetpm(Nxtmon), Day, Ndays)

      lzrat = Lzs / Lzsn

      !       it is time to recalculate et opportunity parameter
      !       rparm is max et opportunity - inches/ivl
      IF (Lzetp <= 0.99999) THEN
         !THJ      old case
         Rparm = 0.25 / (1.0 - Lzetp) * lzrat * Delt60 / 24.0
      ELSE
         !THJ      new case - dummy value for rparm
         Rparm = 1.0E10
      END IF
   END IF

   IF (Rempet <= 0.0) THEN
      !       no more et demand
      Lzet = 0.0
      !       there remains an et demand
   ELSE IF (Lzs > 0.02) THEN
      !         assume et can take place
      !THJ          IF (ABS (LZETP- 1.0) .LE. 1.0E-5) THEN
      IF (Lzetp >= 0.99999) THEN
         !           special case - will try to draw et from whole land
         !           segment at remaining potential rate
         !THJ            LZPET= REMPET
         lzpet = Rempet * Lzetp
         !THJ-IHM begin change
         !           lzet depends on et opportunity parameter
      ELSE IF (Vlefg <= 1) THEN
         !             usual case - desired et will vary over the whole land seg
         !THJ-IHM end change
         IF (Rempet > Rparm) THEN
            !               potential exceeds opportunity
            lzpet = 0.5 * Rparm
         ELSE
            !               potential exceeds opportunity over only part of the
            !               land segment
            lzpet = Rempet * (1.0 - Rempet / (2.0 * Rparm))
         END IF

         !               reduce the et to account for area devoid of vegetation
         IF (Lzetp < 0.5) lzpet = lzpet * 2.0 * Lzetp
         !THJ-IHM begin change
      ELSE IF (Vlefg >= 2) THEN
         !             et constant over whole land seg
         IF (lzrat < 1.0) THEN
            !               soil moisture below field capacity so et reduced
            lzpet = Lzetp * lzrat * Rempet
         ELSE
            !               maximum et
            lzpet = Lzetp * Rempet
         END IF
         !THJ-IHM end change
      END IF

      IF (lzpet < (Lzs - 0.02)) THEN
         !           lower zone et will not exhaust storage, so empty at
         !           potential
         Lzet = lzpet
      ELSE
         !           lower zone et is limited by quantity available
         Lzet = Lzs - 0.02
      END IF

      !         update variables
      Lzs = Lzs - Lzet
      Taet = Taet + Lzet
      Rempet = Rempet - Lzet
   ELSE
      !         assume no et can take place
      Lzet = 0.0
   END IF

END SUBROUTINE etlzon


SUBROUTINE etuzon(Uzsn, Rempet, Uzs, Taet, Uzet)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate ET from the upper zone

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Uzet

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UZSN   - upper zone nominal storage
   !     REMPET - ???
   !     UZS    - initial upper zone storage
   !     TAET   - ???
   !     UZET   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL etuzs

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL etuzs(Uzsn, Rempet, Uzs, Uzet)

   !     update totals
   Taet = Taet + Uzet
   Rempet = Rempet - Uzet

END SUBROUTINE etuzon


SUBROUTINE etuzs(Uzsn, Rempet, Uzs, Uzet)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This is a subsidiary subroutine for computing upper zone ET.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Rempet
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Uzet

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UZSN   - upper zone nominal storage
   !     REMPET - ???
   !     UZS    - initial upper zone storage
   !     UZET   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: uzpet, uzrat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Uzs > 0.001) THEN
      !       there is et from the upper zone
      !       estimate the uzet opportunity
      uzrat = Uzs / Uzsn
      IF (uzrat > 2.0) THEN
         uzpet = Rempet
      ELSE
         uzpet = 0.5 * uzrat * Rempet
      END IF

      !       calculate the actual et
      IF (uzpet > Uzs) THEN
         !         upper zone et is limited by quantity available
         Uzet = Uzs
         Uzs = 0.0
      ELSE
         !         upper zone et will not exhaust storage, so empty at
         !         potential
         Uzet = uzpet
         Uzs = Uzs - Uzet
      END IF
   ELSE
      !       there is no et from upper zone
      Uzet = 0.0
   END IF

END SUBROUTINE etuzs


SUBROUTINE evapt(Pet, Basetp, Uzsn, Agwetp, Kvary, Dayfg, Vlefg, Lzetpm, Mon, Nxtmon, Day, Ndays, &
      & Lzsn, Delt60, Rtopfg, Ncanpy, Agwo, Ceps, Uzs, Agws, Gwvs, Lzetp, Rparm, Lzs, &
      & Surs, Rempet, Taet, Baset, Cepe, Uzet, Agwet, Lzet, Suret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate evapotranspiration (ET)

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Pet
   REAL, INTENT(IN) :: Basetp
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Agwetp
   REAL, INTENT(IN) :: Kvary
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vlefg
   REAL, INTENT(IN), DIMENSION(12) :: Lzetpm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Lzsn
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Rtopfg
   INTEGER, INTENT(IN) :: Ncanpy
   REAL, INTENT(INOUT) :: Agwo
   REAL, INTENT(INOUT), DIMENSION(5) :: Ceps
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Gwvs
   REAL, INTENT(INOUT) :: Lzetp
   REAL, INTENT(INOUT) :: Rparm
   REAL, INTENT(INOUT) :: Lzs
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT) :: Baset
   REAL, INTENT(INOUT), DIMENSION(5) :: Cepe
   REAL, INTENT(INOUT) :: Uzet
   REAL, INTENT(INOUT) :: Agwet
   REAL, INTENT(INOUT) :: Lzet
   REAL, INTENT(INOUT) :: Suret

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PET    - ???
   !     BASETP - ???
   !     UZSN   - upper zone nominal storage
   !     AGWETP - ???
   !     KVARY  - ???
   !     DAYFG  - flag for first day or day change
   !     VLEFG  - ???
   !     LZETPM - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     LZSN   - ???
   !     DELT60 - simulation time interval in hours
   !     RTOPFG - surface runoff routing flag
   !     NCANPY - number of canopy layers
   !     AGWO   - ???
   !     CEPS   - ???
   !     UZS    - initial upper zone storage
   !     AGWS   - ???
   !     GWVS   - ???
   !     LZETP  - ???
   !     RPARM  - ???
   !     LZS    - ???
   !     SURS   - ???
   !     REMPET - ???
   !     TAET   - ???
   !     BASET  - ???
   !     CEPE   - ???
   !     UZET   - ???
   !     AGWET  - ???
   !     LZET   - ???
   !     SURET  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL etagw, etbase, etlzon, etuzon, evicep, evsur

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Taet is total actual et - inches/ivl
   Taet = 0.0
   !     Rempet is remaining potential et - inches/ivl
   Rempet = Pet
   IF (Rempet > 0.0) THEN
      !       simulate et from baseflow
      CALL etbase(Basetp, Agwo, Rempet, Taet, Baset)

      IF (Rempet > 0.0) THEN
         !         simulate evaporation from interception
         CALL evicep(Ncanpy, Ceps, Rempet, Taet, Cepe)

         IF (Rempet > 0.0) THEN
            !           simulate evaporation from surface detention
            IF (Rtopfg == 3) THEN
               CALL evsur(Surs, Rempet, Taet, Suret)
            ELSE
               Suret = 0.0
            END IF

            IF (Rempet > 0.0) THEN
               !             simulate et from the upper zone
               CALL etuzon(Uzsn, Rempet, Uzs, Taet, Uzet)

               IF (Rempet > 0.0) THEN
                  !                 simulate et from active groundwater
                  CALL etagw(Agwetp, Kvary, Rempet, Agws, Taet, Gwvs, Agwet)
               ELSE
                  Agwet = 0.0
               END IF
            ELSE
               Uzet = 0.0
               Agwet = 0.0
            END IF
         ELSE
            Suret = 0.0
            Uzet = 0.0
            Agwet = 0.0
         END IF
      ELSE
         Cepe = 0.0
         Suret = 0.0
         Uzet = 0.0
         Agwet = 0.0
      END IF
   ELSE
      Baset = 0.0
      Cepe = 0.0
      Suret = 0.0
      Uzet = 0.0
      Agwet = 0.0
   END IF

   !     Et from lower zone is handled here because it must be called
   !     every interval to make sure that seasonal variation in
   !     parameter LZETP and recalculation of RPARM are correctly done
   !     simulate ET from the lower zone
   CALL etlzon(Dayfg, Vlefg, Mon, Day, Lzetpm, Nxtmon, Ndays, Lzsn, Delt60, Lzetp, Rempet, Rparm, &
         & Lzs, Taet, Lzet)

END SUBROUTINE evapt


SUBROUTINE evicep(Ncanpy, Ceps, Rempet, Taet, Cepe)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate evaporation from interception storage.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncanpy
   REAL, INTENT(INOUT), DIMENSION(5) :: Ceps
   REAL, INTENT(INOUT) :: Rempet
   REAL, INTENT(INOUT) :: Taet
   REAL, INTENT(INOUT), DIMENSION(5) :: Cepe

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NCANPY - number of canopy layers
   !     CEPS   - interception storage by layer
   !     REMPET - remaining pet
   !     TAET   - total actual et
   !     CEPE   - et by layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Ncanpy
      IF (Ceps(i) > 0.0) THEN
         !         there is something in interception storage to evaporate
         IF (Rempet > Ceps(i)) THEN
            !           evaporation from interception storage is limited
            !           by quantity available
            Cepe(i) = Ceps(i)
            Ceps(i) = 0.0
         ELSE
            !           interception evaporation will not exhaust storage, so
            !           empty at potential
            Cepe(i) = Rempet
            Ceps(i) = Ceps(i) - Cepe(i)
         END IF

         !         update totals
         Taet = Taet + Cepe(i)
         Rempet = Rempet - Cepe(i)
      ELSE
         !         there is no evaporation from interception storage in this layer
         Cepe(i) = 0.0
      END IF
   END DO

END SUBROUTINE evicep


SUBROUTINE gwater(Deepfr, Gwi, Kvary, Dayfg, Kgw, Agwli, Gwirr, Agws, Gwvs, Igwi, Agwi, Agwo)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate groundwater behavior.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Deepfr
   REAL, INTENT(IN) :: Gwi
   REAL, INTENT(IN) :: Kvary
   INTEGER, INTENT(IN) :: Dayfg
   REAL, INTENT(IN) :: Kgw
   REAL, INTENT(IN) :: Agwli
   REAL, INTENT(IN) :: Gwirr
   REAL, INTENT(INOUT) :: Agws
   REAL, INTENT(INOUT) :: Gwvs
   REAL, INTENT(INOUT) :: Igwi
   REAL, INTENT(INOUT) :: Agwi
   REAL, INTENT(INOUT) :: Agwo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DEEPFR - ???
   !     GWI    - ???
   !     KVARY  - ???
   !     DAYFG  - flag for first day or day change
   !     KGW    - ???
   !     AGWLI  - ???
   !     GWIRR  - ???
   !     AGWS   - ???
   !     GWVS   - ???
   !     IGWI   - ???
   !     AGWI   - ???
   !     AGWO   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ainflo, avail

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Gwi > 0.0) THEN
      !       groundwater inflow components
      Igwi = Deepfr * Gwi
      Agwi = Gwi - Igwi
   ELSE
      Igwi = 0.0
      Agwi = 0.0
   END IF

   !     active groundwater
   !     total inflow includes lateral inflow
   ainflo = Agwi + Agwli + Gwirr
   Agwo = 0.0
   !     evaluate groundwater recharge parameter
   IF ((abs(Kvary)) > 0.0) THEN
      !       update the index to variable groundwater slope
      Gwvs = Gwvs + ainflo
      IF (Dayfg == 1) THEN
         !         cut it back
         IF (Gwvs > 0.0001) THEN
            Gwvs = Gwvs * 0.97
         ELSE
            Gwvs = 0.0
         END IF
      END IF

      !       groundwater outflow(baseflow)
      IF (Agws > 1.0E-20) THEN
         !         enough water to have outflow
         Agwo = Kgw * (1.0 + Kvary * Gwvs) * Agws

         !         the following check was added to ensure that AGWS never
         !         goes negative because of excess AGWO.  This can happen
         !         when KVARY*AINFLO*KGW > AGWS, that is when the inflow
         !         is on the order of one thousand times larger than the
         !         starting storage.  Later below, AGWS is checked again
         !         in case AGWO=AVAIL, but numerical roundoff causes a
         !         slightly negative AGWS.

         avail = ainflo + Agws
         !           all flows out
         !            write (99,*) 'GWATER: reduced AGWO',AGWO,' to AVAIL',AVAIL
         IF (Agwo > avail) Agwo = avail
         !         end check
      END IF
   ELSE IF (Agws > 1.0E-20) THEN
      !         enough water to have outflow
      Agwo = Kgw * Agws
   END IF

   !       BRB notes that AGWO can end up less than zero,
   !       force it to zero
   IF (Agwo < 0.0) Agwo = 0.0

   Agws = Agws + (ainflo - Agwo)

   !     This is the second part of the check on AGWS to ensure that it
   !     remains non-negative.
   !       no remaining water - this should happen only with HWTFG=1
   !       it may happen from lateral inflows, which is a bug, in
   !       which case negative values for AGWS should show up in
   !       the output timeseries
   !        write (99,*) 'GWATER: reset AGWS',AGWS,' to zero'
   IF (Agws < 0.0) Agws = 0.0

   !     This is another check added to version 12 to ensure that GWVS
   !     does not exceed AGWS. Without it, if AGWLI is large (from a
   !     large area draining through a narrow border strip, for example),
   !     then GWVS can blow up and cause problems.  However, in earlier
   !     versions, when this check was not present, GWVS sometimes
   !     strayed just above AGWS without causing noticeable problems.
   !     In order to avoid changing existing results, a small tolerance
   !     is allowed.  If this code receives extensive revamping where
   !     small changes in results are expected, the tolerance should
   !     be removed.  A similar tolerance is found in subroutine ETAGW.
   IF (abs(Kvary) > 0.0) THEN
      !       check variable storage
      IF (Gwvs > (Agws + 0.0)) THEN
         !         reduce variable storage
         !         write(99,*)'GWATER: reduced GWVS',GWVS,' to AGWS',AGWS,GWVS-AGWS
         !          GWVS= AGWS
      END IF
   END IF

END SUBROUTINE gwater


SUBROUTINE icept(Vcsfg, Dayfg, Cepscm, Mon, Nxtmon, Day, Ndays, Supy, Irrcep, Ncanpy, Cepsc, Ceps, &
      & Cepo)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the interception of moisture by vegetal or other
   !     ground cover.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Vcsfg
   INTEGER, INTENT(IN) :: Dayfg
   REAL, INTENT(IN), DIMENSION(12, 5) :: Cepscm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Supy
   REAL, INTENT(IN) :: Irrcep
   INTEGER, INTENT(IN) :: Ncanpy
   REAL, INTENT(INOUT), DIMENSION(5) :: Cepsc
   REAL, INTENT(INOUT), DIMENSION(5) :: Ceps
   REAL, INTENT(INOUT), DIMENSION(5) :: Cepo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VCSFG  - intercepton storage varies montly flag
   !     DAYFG  - flag for first day or day change
   !     CEPSCM - monthly interception storage values
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     SUPY   - moisture supply
   !     IRRCEP - irrigation application subject to interception
   !     NCANPY - number of canopy layers
   !     CEPSC  - interception storage capacity
   !     CEPS   - interception storage
   !     CEPO   - outflow from interception storage

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   REAL :: lsupy

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      IF (Vcsfg == 1) THEN
         !         interception capacity allowed to vary throughout the year
         !         interpolate for the daily value
         !         linearly interpolate cepsc between two values from the
         !         monthly array cepscm(12)
         DO i = 1, Ncanpy
            Cepsc(i) = dayval(Cepscm(Mon, i), Cepscm(Nxtmon, i), Day, Ndays)
         END DO
         !         interception capacity does not vary throughout the year
         !         cepsc value has been supplied by the run interpreter
      END IF
   END IF

   !     add to interception storage in each layer
   lsupy = Supy + Irrcep
   DO i = 1, Ncanpy
      Ceps(i) = Ceps(i) + lsupy
      IF (Ceps(i) > Cepsc(i)) THEN
         !         there is outflow from interception storage
         Cepo(i) = Ceps(i) - Cepsc(i)
         Ceps(i) = Cepsc(i)
      ELSE
         Cepo(i) = 0.0
      END IF
      lsupy = Cepo(i)
   END DO

END SUBROUTINE icept


SUBROUTINE intflw(Dayfg, Vircfg, Ircm, Mon, Nxtmon, Day, Ndays, Delt60, Ifwi, Ifwli, Irc, Ifwk1, &
      & Ifwk2, Ifws, Uzs, Ifwo)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate interflow.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vircfg
   REAL, INTENT(IN), DIMENSION(12) :: Ircm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Ifwi
   REAL, INTENT(IN) :: Ifwli
   REAL, INTENT(INOUT) :: Irc
   REAL, INTENT(INOUT) :: Ifwk1
   REAL, INTENT(INOUT) :: Ifwk2
   REAL, INTENT(INOUT) :: Ifws
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Ifwo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VIRCFG - ???
   !     IRCM   - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     DELT60 - simulation time interval in hours
   !     IFWI   - ???
   !     IFWLI  - ???
   !     IRC    - ???
   !     IFWK1  - ???
   !     IFWK2  - ???
   !     IFWS   - ???
   !     UZS    - initial upper zone storage
   !     IFWO   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy, inflo, kifw, value

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      !         interflow recession constant is allowed to vary
      !         throughout the year
      !         interpolate for the daily value
      !         linearly interpolate irc between two values from the
      !         monthly array ircm(12)
      !         interflow recession constant does not vary throughout the
      !         year.  irc value has been supplied by the run interpreter
      IF (Vircfg == 1) Irc = dayval(Ircm(Mon), Ircm(Nxtmon), Day, Ndays)

      !       derive parameters used in routing
      dummy = 24.0 / Delt60
      kifw = -log(Irc) / dummy
      Ifwk2 = 1.0 - exp(-kifw)
      Ifwk1 = 1.0 - (Ifwk2 / kifw)
   END IF

   !     surface and near-surface zones of the land segment have not
   !     been subdivided into blocks
   inflo = Ifwi + Ifwli
   value = inflo + Ifws
   IF (value > 0.00002) THEN
      !       there is something worth routing
      Ifwo = (Ifwk1 * inflo) + (Ifwk2 * Ifws)
      Ifws = value - Ifwo
   ELSE
      !       nothing worth routing-dump back to uzs
      Ifwo = 0.0
      Ifws = 0.0
      Uzs = Uzs + value
   END IF

END SUBROUTINE intflw


SUBROUTINE lzone(Iperc, Lzirr, Lzrat, Ifrdfg, Lzfrac, Lzs, Rlzrat, Lzi)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate lower zone behavior.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Iperc
   REAL, INTENT(IN) :: Lzirr
   REAL, INTENT(IN) :: Lzrat
   INTEGER, INTENT(IN) :: Ifrdfg
   REAL, INTENT(INOUT) :: Lzfrac
   REAL, INTENT(INOUT) :: Lzs
   REAL, INTENT(INOUT) :: Rlzrat
   REAL, INTENT(INOUT) :: Lzi

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IPERC  - ???
   !     LZIRR  - ???
   !     LZRAT  - ???
   !     IFRDFG - selects IHM infiltration redistribution (optional method)
   !     LZFRAC - ???
   !     LZS    - ???
   !     RLZRAT - ???
   !     LZI    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: exfact, indx, lperc

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     5/2004  brb added optional infiltration distribution method for IHM; selected with IFRDFG >
   ! 0

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lperc = Iperc + Lzirr
   IF (lperc > 0.0) THEN
      !       if necessary, recalculate the fraction of infiltration plus
      !       percolation which will be taken by lower zone
      IF (abs(Lzrat - Rlzrat) > 0.02 .OR. Ifrdfg/=0) THEN
         !         it is time to recalculate
         Rlzrat = Lzrat
         IF (Lzrat <= 1.0) THEN
            IF (Ifrdfg == 0) THEN
               !             standard method
               indx = 2.5 - 1.5 * Lzrat
               Lzfrac = 1.0 - Lzrat * (1.0 / (1.0 + indx))**indx
            ELSE
               !             IHM method
               Lzfrac = 1.0
            END IF
         ELSE IF (Ifrdfg == 0) THEN
            !             standard method
            indx = 1.5 * Lzrat - 0.5
            Lzfrac = (1.0 / (1.0 + indx))**indx
         ELSE
            !             IHM method
            exfact = -1.0 * real(Ifrdfg)
            Lzfrac = exp(exfact * (Lzrat - 1.0))
         END IF
         !         keep the old value of lzfrac
      END IF

      !       lower zone inflow
      Lzi = Lzfrac * lperc
      Lzs = Lzs + Lzi
   ELSE
      !       no inflow
      Lzi = 0.0
   END IF

END SUBROUTINE lzone


SUBROUTINE proute(Psur, Rtopfg, Delt60, Dec, Src, Messu, Msgfl, Lsno, Surs, Ecnt2, Suro)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine how much potential surface detention (PSUR) runs
   !     off in one simulation interval.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Psur
   INTEGER, INTENT(IN) :: Rtopfg
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Dec
   REAL, INTENT(IN) :: Src
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Lsno
   REAL, INTENT(INOUT) :: Surs
   INTEGER, INTENT(INOUT) :: Ecnt2
   REAL, INTENT(INOUT) :: Suro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PSUR   - ???
   !     RTOPFG - ???
   !     DELT60 - simulation time interval in hours
   !     DEC    - ???
   !     SRC    - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     LSNO   - line number in the opn sequence block of uci
   !     ECNT2  - ???
   !     SURS   - ???
   !     SURO   - surface output

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a1, change, dfact, dfsuro, dsuro, dterm, dummy, fact, ffact, fsuro, ratio, ssupr, &
         & sterm, surse, sursm, sursnw, tsuro
   INTEGER :: count, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 303

   IF (Psur <= 0.0002) THEN
      !       send what is on the overland flow plane straight to the
      !       channel
      Suro = Psur
      Surs = 0.0
      !       something is worth routing on the surface
   ELSE IF (Rtopfg/=1) THEN
      !         do routing the new way
      !         estimate the rate of supply to the overland flow surface -
      !         inches/hour
      ssupr = (Psur - Surs) / Delt60
      !         determine equilibrium depth for this supply rate
      surse = 0.0
      IF (ssupr > 0.0) surse = Dec * ssupr**0.6
      !         determine runoff by iteration - newton's method
      !         estimate the new surface storage
      sursnw = Psur
      Suro = 0.0
      count = 0
      Loop_1_1: DO
         !         dountil relative error is small
         IF (ssupr > 0.0) THEN
            ratio = sursnw / surse
            IF (ratio <= 1.0) THEN
               !               flow is increasing
               fact = 1.0 + 0.6 * ratio**3
            ELSE
               fact = 1.6
            END IF
         ELSE
            !             ratio is arbitrarily large for supply rate <= 0
            ratio = 1.0E30
            fact = 1.6
         END IF

         !           coefficient in outflow equation
         a1 = Delt60 * Src * fact**1.667
         sterm = sursnw**1.667
         count = count + 1
         ffact = a1 * sterm
         fsuro = ffact - Suro
         dfact = -1.667 * ffact
         dfsuro = dfact / sursnw - 1.0
         IF (ratio <= 1.0) THEN
            !             additional term required in derivative wrt suro
            dterm = dfact / (fact * surse) * 1.8 * ratio**2
            dfsuro = dfsuro + dterm
         END IF
         dsuro = fsuro / dfsuro

         IF (count > 100) THEN
            !             error message -- didn't converge
            CALL omsti(Lsno)
            CALL omstr(surse)
            CALL omstr(Suro)
            CALL omstr(sursnw)
            CALL omstr(fsuro)
            CALL omstr(dfsuro)
            CALL omstr(dsuro)
            sgrp = 3
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt2)
         END IF

         Suro = Suro - dsuro
         !           boundary condition- don't let suro go negative
         IF (Suro <= 1.0E-10) Suro = 0.0
         sursnw = Psur - Suro
         change = 0.0

         IF ((abs(Suro)) > 0.0) change = abs(dsuro / Suro)

         IF (change < 0.01) THEN
            !         enddo
            Surs = sursnw
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !         do routing the way it is done in arm, nps, and hspx
      !         estimate the rate of supply to the overland flow surface -
      !         inches/ivl
      ssupr = Psur - Surs
      !         estimate the mean surface detention storage over the
      !         interval
      sursm = (Surs + Psur) * 0.5
      !         estimate the equilibrium detention depth for this supply
      !         rate - surse
      IF (ssupr > 0.0) THEN
         !           preliminary estimate of surse
         dummy = Dec * ssupr**0.6
         IF (dummy > sursm) THEN
            !             flow is increasing
            surse = dummy
            dummy = sursm * (1.0 + 0.6 * (sursm / surse)**3)
         ELSE
            !             flow on surface is at equilibrium or receding
            dummy = sursm * 1.6
         END IF
      ELSE
         !           flow on the surface is receding - equilibrium detention is
         !           assumed equal to actual detention
         dummy = sursm * 1.6
      END IF

      tsuro = Delt60 * Src * dummy**1.667

      !         check the temporary calculation of surface outflow
      IF (tsuro > Psur) THEN
         !           too much surface runoff is estimated
         Suro = Psur
         Surs = 0.0
      ELSE
         Suro = tsuro
         Surs = Psur - Suro
      END IF
   END IF

   !       fix bug in on PC - underflow leads to "not a number"
   IF (Suro <= 1.0E-10) Suro = 0.0

END SUBROUTINE proute


SUBROUTINE surfac(Lzrat, Infilt, Infexp, Inffac, Infild, Fsmsfg, Dayfg, Vnnfg, Nsurm, Lsur, Slsur, &
      & Vifwfg, Intfwm, Msupy, Uzsn, Uzs, Delt60, Uzra, Intgrl, Rtopfg, Uzfg, Mon, &
      & Nxtmon, Day, Ndays, Lsno, Messu, Msgfl, Datim, Nsrows, Nscols, Surtab, Dec, Src, &
      & Nsur, Intfw, Surs, Ecnt1, Ecnt2, Infil, Uzi, Ifwi, Suro)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Distribute the water available for infiltration and runoff -
   !     units of fluxes are in./ivl

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Lzrat
   REAL, INTENT(IN) :: Infilt
   REAL, INTENT(IN) :: Infexp
   REAL, INTENT(IN) :: Inffac
   REAL, INTENT(IN) :: Infild
   INTEGER, INTENT(IN) :: Fsmsfg
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vnnfg
   REAL, INTENT(IN), DIMENSION(12) :: Nsurm
   REAL, INTENT(IN) :: Lsur
   REAL, INTENT(IN) :: Slsur
   INTEGER, INTENT(IN) :: Vifwfg
   REAL, INTENT(IN), DIMENSION(12) :: Intfwm
   REAL, INTENT(IN) :: Msupy
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN), DIMENSION(10) :: Uzra
   REAL, INTENT(IN), DIMENSION(10) :: Intgrl
   INTEGER, INTENT(IN) :: Rtopfg
   INTEGER, INTENT(IN) :: Uzfg
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Nsrows
   INTEGER, INTENT(IN) :: Nscols
   REAL, INTENT(IN), DIMENSION(100) :: Surtab
   REAL, INTENT(INOUT) :: Dec
   REAL, INTENT(INOUT) :: Src
   REAL, INTENT(INOUT) :: Nsur
   REAL, INTENT(INOUT) :: Intfw
   REAL, INTENT(INOUT) :: Surs
   INTEGER, INTENT(INOUT) :: Ecnt1
   INTEGER, INTENT(INOUT) :: Ecnt2
   REAL, INTENT(OUT) :: Infil
   REAL, INTENT(INOUT) :: Uzi
   REAL, INTENT(OUT) :: Ifwi
   REAL, INTENT(INOUT) :: Suro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LZRAT  - ???
   !     INFILT - ???
   !     INFEXP - ???
   !     INFFAC - ???
   !     INFILD - ???
   !     FSMSFG - ???
   !     DAYFG  - flag for first day or day change
   !     VNNFG  - ???
   !     NSURM  - ???
   !     LSUR   - ???
   !     SLSUR  - ???
   !     VIFWFG - ???
   !     INTFWM - ???
   !     MSUPY  - ???
   !     UZSN   - upper zone nominal storage
   !     UZS    - initial upper zone storage
   !     DELT60 - simulation time interval in hours
   !     UZRA   - ???
   !     INTGRL - ???
   !     RTOPFG - ???
   !     UZFG   - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     DATIM  - date and time of day
   !     NSROWS - number of rows in ftable
   !     NSCOLS - number of columns in ftable
   !     SURTAB - ftable stored as an array
   !     DEC    - ???
   !     SRC    - ???
   !     NSUR   - ???
   !     INTFW  - ???
   !     SURS   - ???
   !     ECNT1  - ???
   !     ECNT2  - ???
   !     INFIL  - ???
   !     UZI    - ???
   !     IFWI   - ???
   !     SURO   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ibar, imax, imin, ratio

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dispos

   !     + + + INRINSICS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Establish locations of sloping lines on infiltration/inflow/sur
   !     runoff figure.  Prefix "I" refers to "infiltration" line
   !     Ibar is the mean infiltration capacity over the segment
   !     internal units of INFILT are inches/ivl
   ibar = Infilt / (Lzrat**Infexp)

   !       adjust ibar to account for frozen ground
   IF (Inffac < 1.0) ibar = ibar * Inffac

   !     find the maximum and minimum infiltration capacities
   imax = ibar * Infild
   !     Infild is an input parameter - ratio of maximum to mean
   !     infiltration capacity
   imin = ibar - (imax - ibar)

   IF ((Fsmsfg == 1) .OR. (Dayfg == 1)) THEN
      !       it is time to recompute any varying parameters
      !         mannings n is allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate nsur between two values from the
      !         monthly array nsurm(12)
      !         mannings n does not vary throughout the year.
      !         nsur value has been supplied by the run interpreter
      IF (Vnnfg == 1) Nsur = dayval(Nsurm(Mon), Nsurm(Nxtmon), Day, Ndays)

      IF (Rtopfg <= 1) THEN
         !         calculate parameters for routing surface runoff
         Dec = 0.00982 * (Nsur * Lsur / sqrt(Slsur))**0.6
         Src = 1020.0 * (sqrt(Slsur) / (Nsur * Lsur))
      END IF

      !         interflow parmeters are allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate intfw between two values from the
      !         monthly array intfwm(12)
      !         interflow parameter does not vary throughout the year.
      !         intfw value has been supplied by the run interpreter
      IF (Vifwfg == 1) Intfw = dayval(Intfwm(Mon), Intfwm(Nxtmon), Day, Ndays)
   END IF

   !     Ratio is the ratio of the ordinates of the "infiltration +
   !     interflow" line to those of the "infiltration" line
   ratio = Intfw * (2.0**Lzrat)
   IF (ratio <= 1.0) ratio = 1.0001

   !     now allocate the water among the alternative destinations
   !     surface and near-surface zones of the land-segment have
   !     not been subdivided into blocks
   !     determine what happens to the moisture supply
   CALL dispos(imin, imax, ratio, Msupy, Uzsn, Uzs, Delt60, Dec, Src, Uzra, Intgrl, Rtopfg, Uzfg, &
         & Lsno, Messu, Msgfl, Datim, Nsrows, Nscols, Surtab, Surs, Ecnt1, Ecnt2, Infil, Uzi, &
         & Ifwi, Suro)

END SUBROUTINE surfac


SUBROUTINE uzinf(Pdro, Uzsn, Uzs, Uzra, Intgrl, Lsno, Messu, Msgfl, Datim, Ecnt1, Uzi)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute the inflow to the upper zone during this time interval.
   !     Do this using a table look-up to handle the non-analytic integral
   !     given in supporting documentation.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Pdro
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN), DIMENSION(10) :: Uzra
   REAL, INTENT(IN), DIMENSION(10) :: Intgrl
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(INOUT) :: Ecnt1
   REAL, INTENT(INOUT) :: Uzi

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PDRO   - ???
   !     UZSN   - upper zone nominal storage
   !     UZS    - initial upper zone storage
   !     UZRA   - ???
   !     INTGRL - ???
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     ECNT1  - ???
   !     UZI    - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, sclu, sgrp
   REAL :: intg1, intg2, intga, intgb, uzr1, uzr2, uzraa, uzrab

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 303
   !     find the value of the integral at initial UZRA
   uzraa = Uzs / Uzsn
   !     in FORTRAN do not use an ordinary do loop, since the I counter
   !     is needed following the loop
   !     dountil
   i = 0
   Loop_1_1: DO
      i = i + 1
      uzr1 = Uzra(i)
      uzr2 = Uzra(i + 1)
      IF ((uzr2 >= uzraa) .OR. (i == 9)) THEN
         !     enddo

         IF (uzr2 < uzraa) THEN
            !       say that the solution could not be found
            CALL omstd(Datim)
            CALL omsti(Lsno)
            CALL omstr(uzr1)
            CALL omstr(uzr2)
            CALL omstr(uzraa)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt1)
         END IF

         !     do linear interpolation
         intga = Intgrl(i) + (uzraa - uzr1) / (uzr2 - uzr1) * (Intgrl(i + 1) - Intgrl(i))

         !     now find the value of the integral at the end of the time step
         intgb = intga + Pdro / Uzsn

         !     find the value of UZRA after inflow is admitted to the upper
         !     zone - reverse the table look-up process
         !     start with same I just used
         !     in FORTRAN do not use an ordinary do loop, since the I counter
         !     is needed following the loop
         !     dountil
         i = 0
         DO
            i = i + 1
            intg1 = Intgrl(i)
            intg2 = Intgrl(i + 1)
            IF ((intg2 >= intgb) .OR. (i == 9)) THEN
               !     enddo

               IF (intg2 < intgb) THEN
                  !       say that the solution could not be found
                  CALL omstd(Datim)
                  CALL omsti(Lsno)
                  CALL omstr(intg1)
                  CALL omstr(intg2)
                  CALL omstr(intgb)
                  sgrp = 2
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt1)
               END IF

               !     do linear interpolation
               uzrab = Uzra(i) + (intgb - intg1) / (intg2 - intg1) * (Uzra(i + 1) - Uzra(i))

               !     now it is known how much the inflow will change UZRA -
               !     translate this to a quantity of inflow, inches/ivl
               Uzi = (uzrab - uzraa) * Uzsn
               !       negative inflow shouldn't happen, but does for
               !       extremely small PDRO
               !        IF (UZI .LT. -1.0E-3) THEN
               !          error - @@@ warn about bad value
               !          WRITE (99,*) 'UZINF: UZI highly negative -',UZI
               !        END IF
               IF (Uzi < 0.0) Uzi = 0.0
               EXIT Loop_1_1
            END IF
         END DO
      END IF
   END DO Loop_1_1

END SUBROUTINE uzinf


SUBROUTINE uzinf2(Pdro, Uzsn, Uzs, Uzi)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute inflow to upper zone during this interval, using
   !     "fully forward" type algorithm  as used in HSPX,ARM and NPS.
   !     Note:  although this method should give results closer to those
   !     produced by HSPX, etc., its output will be more sensitive to
   !     Delt than that given by subroutine uzinf

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Pdro
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(OUT) :: Uzi

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PDRO   - ???
   !     UZSN   - upper zone nominal storage
   !     UZS    - initial upper zone storage
   !     UZI    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: k1, k2, uzfrac, uzrat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   uzrat = Uzs / Uzsn

   IF (uzrat < 2.0) THEN
      k1 = 3.0 - uzrat
      uzfrac = 1.0 - (uzrat * 0.5) * ((1.0 / (1.0 + k1))**k1)
   ELSE

      k2 = (2.0 * uzrat) - 3.0
      uzfrac = (1.0 / (1.0 + k2))**k2
   END IF

   Uzi = Pdro * uzfrac

END SUBROUTINE uzinf2


SUBROUTINE uzone(Uzsn, Uzi, Uzli, Uzirr, Infilt, Inffac, Lzrat, Uzs, Perc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate upper zone behavior.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Uzi
   REAL, INTENT(IN) :: Uzli
   REAL, INTENT(IN) :: Uzirr
   REAL, INTENT(IN) :: Infilt
   REAL, INTENT(IN) :: Inffac
   REAL, INTENT(IN) :: Lzrat
   REAL, INTENT(INOUT) :: Uzs
   REAL, INTENT(INOUT) :: Perc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UZSN   - upper zone nominal storage
   !     UZI    - ???
   !     UZLI   - lateral inflow into upper zone
   !     UZIRR  - irrigation application into upper zone
   !     INFILT - ???
   !     INFFAC - ???
   !     LZRAT  - ???
   !     UZS    - initial upper zone storage
   !     PERC   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: uzrat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     percolation will be based on UZRAT at the start of the interval
   uzrat = Uzs / Uzsn

   !     add inflow to UZS
   Uzs = Uzs + Uzi + Uzli + Uzirr

   !     percolation
   IF ((uzrat - Lzrat) > 0.01) THEN
      !       simulate percolation
      !       units of perc are inches/ivl
      Perc = 0.1 * Infilt * Inffac * Uzsn * (uzrat - Lzrat)**3

      IF (Perc > Uzs) THEN
         !         computed value is too high so merely empty storage
         Perc = Uzs
         Uzs = 0.0
      ELSE
         !         computed value is ok
         Uzs = Uzs - Perc
      END IF
   ELSE
      !       assume there is no percolation
      Perc = 0.0
   END IF

END SUBROUTINE uzone


SUBROUTINE pwaacc(Frmrow, Torow)
   USE hspf_scratch_cplpw, ONLY: &
         alifp, &
         ilifp, &
         irrcf1, &
         irrcf2, &
         irrcf3, &
         irrgfg, &
         llifp, &
         pirif, &
         pwcf1, &
         pwcf3, &
         pwcf5, &
         pwcf7, &
         pwif, &
         slifp, &
         ulifp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section PWATER.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i12, i2, i3, i5, i6

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i3 = 3
   i5 = 5
   i6 = 6
   i12 = 12
   !     handle flux groups containing segment-wide variables

   !       lateral input fluxes are being considered and printed
   IF ((SLifp > 0) .OR. (ULifp > 0) .OR. (ILifp > 0) .OR. (LLifp > 0) .OR. (ALifp > 0)) THEN
      CALL accvec(i5, PWif(1, Frmrow), PWif(1, Torow))
   END IF

   CALL accvec(i6, PWcf1(1, Frmrow), PWcf1(1, Torow))

   CALL accvec(i12, PWcf3(1, Frmrow), PWcf3(1, Torow))

   CALL accvec(i6, PWcf5(1, Frmrow), PWcf5(1, Torow))

   CALL accvec(i2, PWcf7(1, Frmrow), PWcf7(1, Torow))

   IF (IRrgfg >= 1) THEN
      !       irrigation turned on
      PIrif(Torow) = PIrif(Torow) + PIrif(Frmrow)
      CALL accvec(i2, IRrcf1(1, Frmrow), IRrcf1(1, Torow))
      CALL accvec(i3, IRrcf2(1, Frmrow), IRrcf2(1, Torow))
      CALL accvec(i6, IRrcf3(1, Frmrow), IRrcf3(1, Torow))
   END IF

END SUBROUTINE pwaacc


SUBROUTINE pwaprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cplpw, ONLY: &
         alifp, &
         bflag, &
         cannam, &
         csnofg, &
         datim, &
         gwdatm, &
         hwtfg, &
         ilifp, &
         irrcf1, &
         irrcf2, &
         irrcf3, &
         irrgfg, &
         llifp, &
         lsno, &
         messu, &
         msgfl, &
         ncanpy, &
         pflag, &
         pwcf1, &
         pwcf3, &
         pwcf5, &
         pwcf7, &
         pwif, &
         pwst1, &
         pwst3, &
         pwst4, &
         pwwcnt, &
         rtopfg, &
         rzws, &
         slifp, &
         ulifp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     water balance, and print out results.  The arrays PSTAT1 through
   !     Pstat3, piflx, and pcflx1 through pcflx7 have identical
   !     structures to PWST1 through PWST3, PWIF, and PWCF1 through
   !     Pwcf7 apart from dropping the dimension lev for fluxes.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i12, i13, i2, i3, i5, i6, j
   REAL, DIMENSION(56) :: aprint
   CHARACTER(8) :: ccepe, unitid
   CHARACTER(8), DIMENSION(6) :: ccflx1, ccflx5
   CHARACTER(8), DIMENSION(12) :: ccflx3
   CHARACTER(256), DIMENSION(56) :: chead
   CHARACTER(8), DIMENSION(5) :: ciflx
   CHARACTER(24), DIMENSION(2) :: cirfx1
   CHARACTER(24), DIMENSION(3) :: cirfx2
   CHARACTER(24), DIMENSION(6) :: cirfx3
   INTEGER, DIMENSION(56) :: clen
   CHARACTER(8), DIMENSION(13) :: cstat1
   CHARACTER(8), DIMENSION(2) :: cwst3
   CHARACTER(2) :: depunt
   REAL :: dfacta, dfactb, pcepe, ppers, pperss, przws, pstatc
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(6) :: pcflx1, pcflx5, pirfx3
   REAL, DIMENSION(12) :: pcflx3
   REAL, DIMENSION(2) :: pcflx7, pirfx1
   REAL, DIMENSION(5) :: piflx
   REAL, DIMENSION(3) :: pirfx2
   REAL, DIMENSION(13) :: pstat1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i5 = 5
   i6 = 6
   i12 = 12
   i13 = 13

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat1(1) = "CEPS"
   cstat1(2) = "CEPS2"
   cstat1(3) = "CEPS3"
   cstat1(4) = "CEPS4"
   cstat1(5) = "CEPS5"
   cstat1(6) = "SURS"
   cstat1(7) = "UZS"
   cstat1(8) = "IFWS"
   cstat1(9) = "LZS"
   cstat1(10) = "AGWS"
   cstat1(11) = "GWVS"
   cstat1(12) = "TGWS"
   cstat1(13) = "GWEL"
   cwst3(1) = "INFFAC"
   cwst3(2) = "PETADJ"
   ccflx1(1) = "SUPY"
   ccflx1(2) = "SURO"
   ccflx1(3) = "IFWO"
   ccflx1(4) = "AGWO"
   ccflx1(5) = "PERO"
   ccflx1(6) = "IGWI"
   ciflx(1) = "SURLI"
   ciflx(2) = "UZLI"
   ciflx(3) = "IFWLI"
   ciflx(4) = "LZLI"
   ciflx(5) = "AGWLI"
   ccflx3(1) = "PET"
   ccepe = "CEPE"
   ccflx3(2) = "CEPE1"
   ccflx3(3) = "CEPE2"
   ccflx3(4) = "CEPE3"
   ccflx3(5) = "CEPE4"
   ccflx3(6) = "CEPE5"
   ccflx3(7) = "SURET"
   ccflx3(8) = "UZET"
   ccflx3(9) = "LZET"
   ccflx3(10) = "AGWET"
   ccflx3(11) = "BASET"
   ccflx3(12) = "TAET"
   ccflx5(1) = "IFWI"
   ccflx5(2) = "UZI"
   ccflx5(3) = "INFIL"
   ccflx5(4) = "PERC"
   ccflx5(5) = "LZI"
   ccflx5(6) = "AGWI"
   cirfx1(1) = "IRRDEM"
   cirfx1(2) = "IRSHRT"
   cirfx2(1) = "IRDRAW1"
   cirfx2(2) = "IRDRAW2"
   cirfx2(3) = "IRDRAW3"
   cirfx3(1) = "IRRAPP1"
   cirfx3(2) = "IRRAPP2"
   cirfx3(3) = "IRRAPP3"
   cirfx3(4) = "IRRAPP4"
   cirfx3(5) = "IRRAPP5"
   cirfx3(6) = "IRRAPP6"

   !     dimensionless variables do not need to be converted
   !     assign conversion constant for dimensional variables with
   !     depth units
   IF (Unitfg == 1) THEN
      !       english units
      dfacta = 1.0
      depunt = "IN"
   ELSE
      !       metric units
      dfacta = 25.4
      depunt = "MM"
   END IF

   dfactb = 0.0

   !     convert dimensional variables to external units

   !     segment-wide state variables
   CALL trnvec(i13, PWst1, dfacta, dfactb, pstat1)
   IF (HWtfg == 1) THEN
      !       using high water table algorithms
      pstat1(13) = pstat1(13) + GWdatm
      IF (Unitfg == 1) THEN
         !         english units
         pstat1(13) = pstat1(13) / 12.0
      ELSE
         !         metric units
         pstat1(13) = pstat1(13) / 39.4
      END IF
   END IF

   !       irrigation considered
   IF (IRrgfg >= 1) przws = RZws * dfacta

   ppers = PWst4(1) * dfacta
   pperss = PWst4(Lev) * dfacta

   !       lateral inflows are being handled
   IF ((SLifp > 0) .OR. (ULifp > 0) .OR. (ILifp > 0) .OR. (LLifp > 0) .OR. (ALifp > 0)) THEN
      CALL trnvec(i5, PWif(1, Lev), dfacta, dfactb, piflx)
   END IF

   !     computed fluxes
   CALL trnvec(i6, PWcf1(1, Lev), dfacta, dfactb, pcflx1)

   CALL trnvec(i12, PWcf3(1, Lev), dfacta, dfactb, pcflx3)

   CALL trnvec(i6, PWcf5(1, Lev), dfacta, dfactb, pcflx5)

   CALL trnvec(i2, PWcf7(1, Lev), dfacta, dfactb, pcflx7)

   IF (IRrgfg >= 1) THEN
      !       irrigation computed fluxes
      CALL trnvec(i2, IRrcf1(1, Lev), dfacta, dfactb, pirfx1)
      CALL trnvec(i3, IRrcf2(1, Lev), dfacta, dfactb, pirfx2)
      CALL trnvec(i6, IRrcf3(1, Lev), dfacta, dfactb, pirfx3)
   END IF

   !     write to unit PRINTU

   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PWATER ***")

      IF (CSnofg == 1) THEN
         !         snow is being considered
         IF (HWtfg == 0) THEN
            !           not using high water table algorithms
            WRITE(Printu, 99002)
            99002 FORMAT(/, "   STATE VARIABLES", 13X, &
                  &"      PERS      CEPS      SURS       UZS      IFWS       LZS", &
                  &"      AGWS      GWVS    INFFAC    PETADJ")
         ELSE
            !           using high water table algorithms
            WRITE(Printu, 99003)
            99003 FORMAT(/, "   STATE VARIABLES", 13X, &
                  &"    PERS    CEPS    SURS     UZS    IFWS     LZS", &
                  &"    AGWS    GWVS    TGWS    GWEL  INFFAC  PETADJ")
         END IF
         !         snow is not being considered
      ELSE IF (HWtfg == 0) THEN
         !           not using high water table algorithms
         WRITE(Printu, 99004)
         99004 FORMAT(/, "   STATE VARIABLES", 13X, &
               &"      PERS      CEPS      SURS       UZS      IFWS       LZS", &
               &"      AGWS      GWVS")
      ELSE
         !           using high water table algorithms
         WRITE(Printu, 99005)
         99005 FORMAT(/, "   STATE VARIABLES", 13X, &
               "    PERS    CEPS    SURS     UZS    IFWS     LZS", &
               &"    AGWS    GWVS    TGWS    GWEL")
      END IF

      IF (Unitfg == 1) THEN
         !         english units
         IF (HWtfg == 0) THEN
            !           not using high water table algorithms
            WRITE(Printu, 99006)
            99006 FORMAT(31X, 8(8X, "IN"))
         ELSE
            !           using high water table algorithms
            WRITE(Printu, 99007)
            99007 FORMAT(31X, 9(6X, "IN"), 6X, "FT")
         END IF
         !         metric units
      ELSE IF (HWtfg == 0) THEN
         !           not using high water table algorithms
         WRITE(Printu, 99008)
         99008 FORMAT(31X, 8(8X, "MM"))
      ELSE
         !           using high water table algorithms
         WRITE(Printu, 99009)
         99009 FORMAT(31X, 9(6X, "MM"), 7X, "M")
      END IF
   END IF

   !     calculate total storage in all canopy layers
   pstatc = 0.0
   DO i = 1, NCanpy
      pstatc = pstatc + pstat1(i)
   END DO

   IF (CSnofg == 1) THEN
      !       snow is being considered
      IF (HWtfg == 1) THEN
         !         using high water table algorithms
         IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99011) ppers, pstatc, &
               & (pstat1(i), i = 6, 13), PWst3
         IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
            !           compile values for binary printout
            acnt = acnt + 1
            aprint(acnt) = ppers
            chead(acnt) = "PERS"
            clen(acnt) = 4
            acnt = acnt + 1
            aprint(acnt) = pstatc
            chead(acnt) = cstat1(1)
            clen(acnt) = len_trim(chead(acnt))
            DO i = 6, 13
               acnt = acnt + 1
               aprint(acnt) = pstat1(i)
               chead(acnt) = cstat1(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            DO i = 1, 2
               acnt = acnt + 1
               aprint(acnt) = PWst3(i)
               chead(acnt) = cwst3(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      ELSE
         !         not using high water table algorithms
         IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99010) ppers, pstatc, &
               & (pstat1(i), i = 6, 11), PWst3
         IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
            !           compile values for binary printout
            acnt = acnt + 1
            aprint(acnt) = ppers
            chead(acnt) = "PERS"
            clen(acnt) = 4
            acnt = acnt + 1
            aprint(acnt) = pstatc
            chead(acnt) = cstat1(1)
            clen(acnt) = len_trim(chead(acnt))
            DO i = 6, 11
               acnt = acnt + 1
               aprint(acnt) = pstat1(i)
               chead(acnt) = cstat1(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            DO i = 1, 2
               acnt = acnt + 1
               aprint(acnt) = PWst3(i)
               chead(acnt) = cwst3(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF
      !       snow is not being considered
   ELSE IF (HWtfg == 1) THEN
      !         using high water table algorithms
      IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99011) ppers, pstatc, &
            & (pstat1(i), i = 6, 13)
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !           compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = ppers
         chead(acnt) = "PERS"
         clen(acnt) = 4
         acnt = acnt + 1
         aprint(acnt) = pstatc
         chead(acnt) = cstat1(1)
         clen(acnt) = len_trim(chead(acnt))
         DO i = 6, 13
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   ELSE
      !         not using high water table algorithms
      IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99010) ppers, pstatc, &
            & (pstat1(i), i = 6, 11)
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !           compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = ppers
         chead(acnt) = "PERS"
         clen(acnt) = 4
         acnt = acnt + 1
         aprint(acnt) = pstatc
         chead(acnt) = cstat1(1)
         clen(acnt) = len_trim(chead(acnt))
         DO i = 6, 11
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (NCanpy > 1) THEN
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99012)
         99012 FORMAT(/, "         CANOPY LAYER           ", "NAME          VALUE")
         DO i = 1, NCanpy
            WRITE(Printu, 99013) i, (CAnnam(j, i), j = 1, 3), pstat1(i), depunt
            99013 FORMAT(11X, i10, 3X, 3A4, 5X, f10.3, 2X, a2)
         END DO
      END IF
   END IF

   IF (IRrgfg == 2) THEN
      !      irrigation demand based on root zone water storage
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99014)
         99014 FORMAT(/, 37X, "RZWS")
      END IF
      IF (Unitfg == 1) THEN
         !         english units
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99015)
            99015 FORMAT(39X, "IN")
         END IF
         !         metric units
      ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99016)
         99016 FORMAT(39X, "MM")
      END IF
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99017) przws
         99017 FORMAT(31X, f10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = przws
         chead(acnt) = "RZWS"
         clen(acnt) = 4
      END IF
   END IF

   !     fluxes
   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99018)
      99018 FORMAT(/, "   FLUXES")
   END IF

   !     external inflows & outflows
   IF ((SLifp > 0) .OR. (ULifp > 0) .OR. (ILifp > 0) .OR. (LLifp > 0) .OR. (ALifp > 0)) THEN
      !       lateral inflow is considered
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99019)
         99019 FORMAT("     EXTNL INFLOWS & OUTFLOWS  ", &
               &"  MOISTURE<-----OUTFLOWS TO STREAM---------->(SUM) DEEP PERC", &
               &"<----------------LATERAL INFLOWS----------------->")
         WRITE(Printu, 99020)
         99020 FORMAT(31X, "      SUPY      SURO      IFWO      AGWO", &
               &"      PERO      IGWI     SURLI      UZLI     IFWLI", "      LZLI     AGWLI")
      END IF

      IF (Unitfg == 1) THEN
         !         english units
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99021)
            99021 FORMAT(31X, 11(8X, "IN"))
         END IF
         !         metric units
      ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99022)
         99022 FORMAT(31X, 11(8X, "MM"))
      END IF

      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99023) pcflx1, piflx
         99023 FORMAT(31X, 11F10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 6
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = piflx(i)
            chead(acnt) = ciflx(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   ELSE
      !       no lateral inflow considered
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99024)
         99024 FORMAT("     EXTNL INFLOWS & OUTFLOWS  ", &
               &"  MOISTURE<-----OUTFLOWS TO STREAM---------->(SUM) DEEP PERC")
         WRITE(Printu, 99025)
         99025 FORMAT(31X, "      SUPY      SURO      IFWO      AGWO", "      PERO      IGWI")
      END IF

      IF (Unitfg == 1) THEN
         !         english units
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99026)
            99026 FORMAT(31X, 6(8X, "IN"))
         END IF
         !         metric units
      ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99027)
         99027 FORMAT(31X, 6(8X, "MM"))
      END IF

      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99028) pcflx1
         99028 FORMAT(31X, 6F10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 6
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     evapotranspiration printout

   IF (HWtfg == 0 .AND. RTopfg/=3) THEN
      !       not using surface water evaporation
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99029)
         99029 FORMAT(/, "     EVAPOTRANSPIRATION         POTENTIAL<---------", &
               &"-----------ET COMPONENTS-------------------->(SUM)")
         WRITE(Printu, 99030)
         99030 FORMAT(31X, "       PET      CEPE      UZET      LZET", &
               & "     AGWET     BASET      TAET")
      END IF
      !       using surface water evaporation
   ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99031)
      99031 FORMAT(/, "     EVAPOTRANSPIRATION         POTENTIAL<---------", &
            &"----------------ET COMPONENTS------------------------", "->(SUM)")
      WRITE(Printu, 99032)
      99032 FORMAT(31X, "       PET      CEPE      SURET     UZET      LZET", &
            &"     AGWET     BASET      TAET")
   END IF

   IF (Unitfg == 1) THEN
      !       english units
      IF (HWtfg == 0 .AND. RTopfg/=3) THEN
         !         not using surface water evaporation
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99033)
            99033 FORMAT(31X, 7(8X, "IN"))
         END IF
         !         using surface water evaporation
      ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99034)
         99034 FORMAT(31X, 8(8X, "IN"))
      END IF
      !       metric units
   ELSE IF (HWtfg == 0 .AND. RTopfg/=3) THEN
      !         not using surface water evaporation
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99035)
         99035 FORMAT(31X, 7(8X, "MM"))
      END IF
      !         using surface water evaporation
   ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99036)
      99036 FORMAT(31X, 8(8X, "MM"))
   END IF

   !     calculate total et from interception - handle multiple layers
   pcepe = 0.0
   DO i = 1, NCanpy
      pcepe = pcepe + pcflx3(i + 1)
   END DO

   IF (HWtfg == 0 .AND. RTopfg/=3) THEN
      !       not using surface water evaporation
      IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99037) pcflx3(1), pcepe, &
            & (pcflx3(i), i = 8, 12)
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = pcflx3(1)
         chead(acnt) = ccflx3(1)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcepe
         chead(acnt) = ccepe
         clen(acnt) = len_trim(chead(acnt))
         DO i = 8, 12
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = ccflx3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   ELSE
      !       using surface water evaporation
      IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99037) pcflx3(1), pcepe, &
            & (pcflx3(i), i = 7, 12)
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = pcflx3(1)
         chead(acnt) = ccflx3(1)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcepe
         chead(acnt) = ccepe
         clen(acnt) = len_trim(chead(acnt))
         DO i = 7, 12
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = ccflx3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (NCanpy > 1) THEN
      !       details of et from layers
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99038)
         99038 FORMAT(/, "         CANOPY LAYER           ", "NAME          VALUE")
         DO i = 1, NCanpy
            WRITE(Printu, 99039) i, (CAnnam(j, i), j = 1, 3), pcflx3(i + 1), depunt
            99039 FORMAT(11X, i10, 3X, 3A4, 5X, f10.3, 2X, a2)
         END DO
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, NCanpy
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i + 1)
            chead(acnt) = ccflx3(i + 1)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     internal fluxes
   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99040)
      99040 FORMAT(/, "     INTERNAL FLUXES", 11X, &
            &"      IFWI       UZI     INFIL      PERC       LZI      AGWI")
   END IF

   IF (Unitfg == 1) THEN
      !       english units
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99041)
         99041 FORMAT(31X, 6(8X, "IN"))
      END IF
      !       metric units
   ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99042)
      99042 FORMAT(31X, 6(8X, "MM"))
   END IF

   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99043) pcflx5
      99043 FORMAT(31X, 6F10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 6
         acnt = acnt + 1
         aprint(acnt) = pcflx5(i)
         chead(acnt) = ccflx5(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (IRrgfg >= 1) THEN
      !       irrigation considered
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99044)
         99044 FORMAT(/, "     IRRIGATION FLUXES", 7X, &
               "     IRRIG   IRRIG<----WITHDRAWALS------->", &
               &"<----------------APPLICATIONS------------------>")
         WRITE(Printu, 99045)
         99045 FORMAT(31X, "  DEMAND   SHORT  EXTERN  ACT GW  RCHRES", &
               &"  CANOPY    SURF   UPPER   LOWER     AGW   TOTAL")
      END IF
      IF (Unitfg == 1) THEN
         !         english units
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99046)
            99046 FORMAT(31X, 11(6X, "IN"))
         END IF
         !         metric units
      ELSE IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99047)
         99047 FORMAT(31X, 11(6X, "MM"))
      END IF
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99048) pirfx1, pirfx2, pirfx3
         99048 FORMAT(31X, 11F8.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pirfx1(i)
            chead(acnt) = cirfx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pirfx2(i)
            chead(acnt) = cirfx2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 6
            acnt = acnt + 1
            aprint(acnt) = pirfx3(i)
            chead(acnt) = cirfx3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     water balance check and report
   IF (Unitfg == 1) THEN
      !       english units
      unitid = "  INCHES"
   ELSE
      !       metric units
      unitid = "      MM"
   END IF

   i = 1
   CALL balchk(i, LSno, DAtim, MEssu, Printu, MSgfl, pperss, ppers, pcflx7(1), pcflx7(2), unitid, &
         & i1, PWwcnt(1))

   IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(3) > 0) THEN
         !         at start of run, write the header
         !          WRITE (BINU) I0,'PERLND  ',LSNO,'PWATER  ',
         !     1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "PWATER  ", acnt, clen, chead)
         !         WRITE (99,*) 'Writing Header PERLND ',LSNO,'PWATER',BFLAG(3)
         !         set bflag to negative to not write headers anymore
         BFlag(3) = -BFlag(3)
      END IF
      !        WRITE (BINU) I1,'PERLND  ', LSNO,'PWATER  ',UNITFG,
      !     1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "PWATER  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99010 FORMAT(31X, 11F10.3)
   99011 FORMAT(31X, 12F8.3)
   99037 FORMAT(31X, 8F10.3)

END SUBROUTINE pwaprt


SUBROUTINE pwarst(Lev)
   USE hspf_scratch_cplpw, ONLY: &
         irrcf1, &
         irrcf2, &
         irrcf3, &
         pirif, &
         pwcf1, &
         pwcf3, &
         pwcf5, &
         pwcf7, &
         pwif, &
         pwst4
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section PWATER.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i12, i2, i3, i5, i6

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i3 = 3
   i5 = 5
   i6 = 6
   i12 = 12
   !     handle flux groups containing

   CALL setvec(i5, 0.0, PWif(1, Lev))

   CALL setvec(i6, 0.0, PWcf1(1, Lev))

   CALL setvec(i12, 0.0, PWcf3(1, Lev))

   CALL setvec(i6, 0.0, PWcf5(1, Lev))

   CALL setvec(i2, 0.0, PWcf7(1, Lev))

   PIrif(Lev) = 0.0

   CALL setvec(i2, 0.0, IRrcf1(1, Lev))
   CALL setvec(i3, 0.0, IRrcf2(1, Lev))
   CALL setvec(i6, 0.0, IRrcf3(1, Lev))

   !     keep present water storage in state variable used for
   !     material balance check
   PWst4(Lev) = PWst4(1)

END SUBROUTINE pwarst


SUBROUTINE pwatpb
   USE hspf_scratch_cplpw, ONLY: &
         aefp, &
         agwet, &
         agwi, &
         agwo, &
         aifp, &
         aofp, &
         basefp, &
         baset, &
         cefp, &
         cepe, &
         cepo, &
         cepofp, &
         cetfp, &
         ifwi, &
         ifwo, &
         igifp, &
         igwi, &
         iifp, &
         inffp, &
         infil, &
         iofp, &
         irapfp, &
         irdmfp, &
         irdraw, &
         irdrfp, &
         irrapp, &
         irrdem, &
         irshfp, &
         irshrt, &
         ivl1, &
         lzet, &
         lzetfp, &
         lzi, &
         lzifp, &
         ncanpy, &
         pcfp, &
         perc, &
         pero, &
         pet, &
         petfp, &
         pofp, &
         rparm, &
         rpmfp, &
         sefp, &
         sofp, &
         supy, &
         supyfp, &
         suret, &
         suri, &
         surifp, &
         suro, &
         taet, &
         taetfp, &
         uefp, &
         uzet, &
         uzi, &
         uzifp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PWATER.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cepet
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (RPmfp >= 1) PAd(RPmfp + IVl1) = RParm

   IF (SUpyfp >= 1) PAd(SUpyfp + IVl1) = SUpy

   IF (SUrifp >= 1) PAd(SUrifp + IVl1) = SUri

   IF (INffp >= 1) PAd(INffp + IVl1) = INfil

   IF (UZifp >= 1) PAd(UZifp + IVl1) = UZi

   IF (IIfp >= 1) PAd(IIfp + IVl1) = IFwi

   IF (SOfp >= 1) PAd(SOfp + IVl1) = SUro

   IF (IOfp >= 1) PAd(IOfp + IVl1) = IFwo

   IF (PCfp >= 1) PAd(PCfp + IVl1) = PErc

   IF (LZifp >= 1) PAd(LZifp + IVl1) = LZi

   IF (AIfp >= 1) PAd(AIfp + IVl1) = AGwi

   IF (IGifp >= 1) PAd(IGifp + IVl1) = IGwi

   IF (AOfp >= 1) PAd(AOfp + IVl1) = AGwo

   IF (POfp >= 1) PAd(POfp + IVl1) = PEro

   IF (PEtfp >= 1) PAd(PEtfp + IVl1) = PEt

   IF (TAetfp >= 1) PAd(TAetfp + IVl1) = TAet

   IF (BAsefp >= 1) PAd(BAsefp + IVl1) = BAset

   cepet = 0.0
   DO i = 1, NCanpy
      IF (CEfp(i) >= 1) THEN
         PAd(CEfp(i) + IVl1) = CEpe(i)
         cepet = cepet + CEpe(i)
      END IF
      IF (CEpofp(i) >= 1) PAd(CEpofp(i) + IVl1) = CEpo(i)
   END DO
   IF (CEtfp >= 1) PAd(CEtfp + IVl1) = cepet

   IF (SEfp >= 1) PAd(SEfp + IVl1) = SUret

   IF (UEfp >= 1) PAd(UEfp + IVl1) = UZet

   IF (AEfp >= 1) PAd(AEfp + IVl1) = AGwet

   IF (LZetfp >= 1) PAd(LZetfp + IVl1) = LZet

   IF (IRdmfp >= 1) PAd(IRdmfp + IVl1) = IRrdem

   IF (IRshfp >= 1) PAd(IRshfp + IVl1) = IRshrt

   DO i = 1, 3
      IF (IRdrfp(i) >= 1) PAd(IRdrfp(i) + IVl1) = IRdraw(i)
   END DO

   DO i = 1, 6
      IF (IRapfp(i) >= 1) PAd(IRapfp(i) + IVl1) = IRrapp(i)
   END DO

END SUBROUTINE pwatpb


SUBROUTINE pwatpt
   USE hspf_scratch_cplpw, ONLY: &
         agws, &
         agwsfp, &
         ceps, &
         cepsfp, &
         cestfp, &
         gwdatm, &
         gwel, &
         gwelfp, &
         gwvs, &
         gwvsfp, &
         ifws, &
         infcfp, &
         inffac, &
         isfp, &
         ivl1, &
         lzs, &
         lzsfp, &
         ncanpy, &
         pers, &
         persfp, &
         petadj, &
         petafp, &
         rzws, &
         rzwsfp, &
         ssfp, &
         surs, &
         tgws, &
         tgwsfp, &
         uzs, &
         uzsfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PWATER.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cepst
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     4/2011  jlk - add canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cepst = 0.0
   DO i = 1, NCanpy
      IF (CEpsfp(i) >= 1) THEN
         PAd(CEpsfp(i) + IVl1) = CEps(i)
         cepst = cepst + CEps(i)
      END IF
   END DO
   IF (CEstfp >= 1) PAd(CEstfp + IVl1) = cepst

   IF (UZsfp >= 1) PAd(UZsfp + IVl1) = UZs

   IF (LZsfp >= 1) PAd(LZsfp + IVl1) = LZs

   IF (SSfp >= 1) PAd(SSfp + IVl1) = SUrs

   IF (ISfp >= 1) PAd(ISfp + IVl1) = IFws

   IF (AGwsfp >= 1) PAd(AGwsfp + IVl1) = AGws

   IF (TGwsfp >= 1) PAd(TGwsfp + IVl1) = TGws

   IF (GWelfp >= 1) PAd(GWelfp + IVl1) = GWel + GWdatm

   IF (PErsfp >= 1) PAd(PErsfp + IVl1) = PErs

   IF (GWvsfp >= 1) PAd(GWvsfp + IVl1) = GWvs

   IF (INfcfp >= 1) PAd(INfcfp + IVl1) = INffac

   IF (PEtafp >= 1) PAd(PEtafp + IVl1) = PEtadj

   IF (RZwsfp >= 1) PAd(RZwsfp + IVl1) = RZws

END SUBROUTINE pwatpt


FUNCTION calcpers(Ncanpy, Ceps, Surs, Ifws, Uzs, Lzs, Tgws)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     calculate total moisture in the pls

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncanpy
   REAL, INTENT(IN), DIMENSION(5) :: Ceps
   REAL, INTENT(IN) :: Surs
   REAL, INTENT(IN) :: Ifws
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN) :: Lzs
   REAL, INTENT(IN) :: Tgws

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NCANPY - number of canopy layers
   !     CEPS   - upper zone nominal storage
   !     SURS   - initial upper zone storage
   !     IFWS   - ???
   !     UZS    - ???
   !     LZS    - ???
   !     TGWS   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cepst
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   REAL :: calcpers

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     4/2011  jlk - added to support canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cepst = 0.0
   DO i = 1, Ncanpy
      cepst = cepst + Ceps(i)
   END DO
   calcpers = cepst + Surs + Ifws + Uzs + Lzs + Tgws

END FUNCTION calcpers
