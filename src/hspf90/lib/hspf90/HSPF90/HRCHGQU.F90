SUBROUTINE pgqual(Osvrec)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhgq, ONLY: &
         addcpm, &
         adpm, &
         alph, &
         aux1fg, &
         aux2fg, &
         bio, &
         biom, &
         biopm, &
         c, &
         cfgas, &
         cforea, &
         cfpres, &
         cfsaex, &
         cinv, &
         cld, &
         cldfg, &
         cldm, &
         concid, &
         conv, &
         datim, &
         daugfg, &
         del, &
         delt, &
         delt60, &
         delth, &
         delts, &
         dopfg, &
         dqal, &
         elev, &
         fact1, &
         gamm, &
         gdaufg, &
         genpm, &
         gqacnm, &
         gqadfg, &
         gqafxm, &
         gqalfg, &
         gqcf10, &
         gqcf11, &
         gqecnt, &
         gqid, &
         gqpm1, &
         gqpm2, &
         gqst, &
         gqwcnt, &
         htfg, &
         hydpm, &
         hydrfg, &
         kcld, &
         lat, &
         len, &
         lit, &
         litfg, &
         lkfg, &
         lset, &
         messu, &
         msgfl, &
         mxgq2, &
         mxgqal, &
         nday, &
         ngq3, &
         ngqual, &
         oxpm1, &
         oxpm4, &
         phflag, &
         photpm, &
         phval, &
         phvalm, &
         phy, &
         phym, &
         phytfg, &
         pivl, &
         pyrend, &
         qalfg, &
         qalgfg, &
         qtyid, &
         rchno, &
         rdqal, &
         reakt, &
         reamfg, &
         roc, &
         rocm, &
         roxfg, &
         roxpm, &
         rrqal, &
         rsed, &
         rsqal, &
         sdcnc, &
         sdcncm, &
         sdfg, &
         sedfg, &
         sqal, &
         tcginv, &
         tempfg, &
         tempm, &
         twat, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input to section gqual of the rchres module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Osvrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OSVREC - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL 1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, cont, i, i1, i2, i4, idelt, idum1, idum2, idum3, idum4, idum5, idum6, idum7, &
         & idum8, idum9, initfg, j, jcitmp, k, l, light, n, newmo, retcod, sclu, sgrp, sub1, &
         & sub2, sub3, sub4, sub5, sub51, sub6, sub7, subk
   INTEGER, DIMENSION(5) :: ival, newdat
   REAL :: r0
   REAL, DIMENSION(10) :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, itable, mdatbl, omsg, omsti, rtable, wmsgtt, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   r0 = 0.0

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " PROCESSING INPUT FOR SECTION GQUAL")
   END IF

   sclu = 346

   !     initialize month-data input
   i = 12 * MXGQAL
   CALL zipr(i, r0, GQafxm)
   CALL zipr(i, r0, GQacnm)

   !     initialize atmospheric deposition fluxes
   i = 5 * MXGQAL
   CALL zipr(i, r0, GQcf10)
   CALL zipr(i, r0, GQcf11)

   !     initialize table-type subscripts
   sub1 = 0
   sub2 = 0
   sub3 = 0
   sub4 = 0
   sub5 = 0
   sub51 = 0
   sub6 = 0
   sub7 = 0
   subk = 0

   !     warning and error message offsets and counter initialization
   i = MXGQAL
   j = 0
   CALL zipi(i, j, GQwcnt)
   i = 8
   CALL zipi(i, j, GQecnt)

   !     table-type gq-gendata
   i2 = 38
   i4 = 8
   CALL itable(i2, i1, i4, UUnits, GQpm1(1))

   !     table-type gq-ad-flags
   i2 = 39
   i4 = MXGQ2
   CALL itable(i2, i1, i4, UUnits, GQadfg)

   !     read in month-data tables where necessary
   DO j = 1, NGqual
      n = 2 * (j - 1) + 1
      IF (GQadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(GQadfg(n), GQafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from qty/ac.day to qty/ft2.ivl
            DO i = 1, 12
               GQafxm(i, j) = GQafxm(i, j) * DElt60 / (24.0 * 43560.0)
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from qty/ha.day to qty/m2.ivl
            DO i = 1, 12
               GQafxm(i, j) = GQafxm(i, j) * DElt60 / (24.0 * 10000.0)
            END DO
         END IF
      END IF
      !         monthly ppn conc must be read
      IF (GQadfg(n + 1) > 0) CALL mdatbl(GQadfg(n + 1), GQacnm(1, j), retcod)
   END DO

   NGq3 = NGqual * 3

   !     quality constituent loop

   DO i = 1, NGqual
      !       table-type gq-qaldata
      i2 = 40
      i4 = 10
      CALL rtable(i2, i, i4, UUnits, rval(1))

      DO k = 1, 5
         GQid(k, i) = rval(k)
      END DO

      DQal(i) = rval(6)
      COncid(i) = rval(7)
      COnv(i) = rval(8)
      QTyid(1, i) = rval(9)
      QTyid(2, i) = rval(10)
      RDqal(i) = REAL(DQal(i) * VOl, KIND=KIND(RDqal(i)))

      !       get reciprocal of unit conversion factor
      CInv(i) = 1.0 / COnv(i)

      !       process flags for this constituent

      !       table-type gq-qalfg
      i2 = 41
      i4 = 7
      CALL itable(i2, i, i4, UUnits, QAlfg(1, i))

      !       table-type gq-flg2
      i2 = 42
      i4 = 7
      CALL itable(i2, i, i4, UUnits, GQpm2(1, i))

      !       process parameters for this constituent

      IF (QAlfg(1, i) == 1) THEN
         !         qual undergoes hydrolysis
         sub1 = sub1 + 1

         !         table-type gq-hydpm
         i2 = 43
         i4 = 4
         CALL rtable(i2, sub1, i4, UUnits, HYdpm(1, i))

         !         convert rates from /sec to /ivl
         DO k = 1, 3
            HYdpm(k, i) = HYdpm(k, i) * DElts
         END DO

      END IF

      IF (QAlfg(2, i) == 1) THEN
         !         qual undergoes oxidation by free radical processes

         !         table-type gq-roxpm
         sub2 = sub2 + 1
         i2 = 44
         i4 = 2
         CALL rtable(i2, sub2, i4, UUnits, ROxpm(1, i))

         !         convert rate from /sec to /ivl
         ROxpm(1, i) = ROxpm(1, i) * DElts
      END IF

      IF (QAlfg(3, i) == 1) THEN
         !         qual undergoes photolysis

         !         table-type gq-photpm
         sub3 = sub3 + 1
         i2 = 45
         i4 = 20
         CALL rtable(i2, sub3, i4, UUnits, PHotpm(1, i))

      END IF

      IF (QAlfg(4, i) == 1) THEN
         !         qual undergoes volatilization
         sub4 = sub4 + 1

         !         table-type gq-cfgas
         i2 = 46
         i4 = 1
         CALL rtable(i2, sub4, i4, UUnits, CFgas(i))

      END IF

      IF (QAlfg(5, i) == 1) THEN
         !         qual undergoes biodegradation
         sub5 = sub5 + 1

         !         table-type gq-biopm
         i2 = 47
         i4 = 3
         CALL rtable(i2, sub5, i4, UUnits, rval(1))
         BIopm(1, i) = rval(1)
         BIopm(2, i) = rval(2)

         !         convert rate from /day to /ivl
         BIopm(1, i) = BIopm(1, i) * DElt60 / 24.0

         !         casentry gqpm2(7,i)
         idum9 = GQpm2(7, i)
         SELECT CASE (idum9)
         CASE (1)
         CASE (2)

            !         case 2
            !           constant value
            BIo(i) = rval(3)
         CASE (3)

            !         case 3
            !           monthly values- table-type mon-bio
            sub51 = sub51 + 1
            i2 = 48
            i4 = 12
            CALL rtable(i2, sub51, i4, UUnits, BIom(1, i))
            !         specifies source of biomass data

            !         case 1
            !           time series
         END SELECT

         !         endcase

      END IF

      IF (QAlfg(6, i) == 1) THEN
         !         qual undergoes "general" decay
         sub6 = sub6 + 1

         !         table-type gq-gendecay
         i2 = 49
         i4 = 2
         CALL rtable(i2, sub6, i4, UUnits, GEnpm(1, i))

         !         convert rate from /day to /ivl
         GEnpm(1, i) = GEnpm(1, i) * DElt60 / 24.0
      END IF

      IF (QAlfg(7, i) == 1) THEN
         !         constituent is sediment-associated-
         !         get all required additional input
         sub7 = sub7 + 1

         !         table-type gq-seddecay
         i2 = 50
         i4 = 4
         CALL rtable(i2, sub7, i4, UUnits, ADdcpm(1, i))

         !         convert rates from /day to /ivl
         ADdcpm(1, i) = ADdcpm(1, i) * DElt60 / 24.0
         ADdcpm(3, i) = ADdcpm(3, i) * DElt60 / 24.0

         !         adsorption/desorption parameters

         !         table-type gq-kd
         i2 = 51
         i4 = 6
         CALL rtable(i2, sub7, i4, UUnits, ADpm(1, 1, i))

         !         table-type gq-adrate
         i2 = 52
         i4 = 6
         CALL rtable(i2, sub7, i4, UUnits, ADpm(1, 2, i))

         !         convert rates from /day to /ivl
         DO k = 1, 6
            ADpm(k, 2, i) = ADpm(k, 2, i) * DElt60 / 24.0
         END DO

         !         table-type gq-adtheta
         i2 = 53
         i4 = 6
         CALL rtable(i2, sub7, i4, UUnits, ADpm(1, 3, i))

         !         table-type gq-sedconc
         i2 = 54
         i4 = 6
         CALL rtable(i2, sub7, i4, UUnits, SQal(1, i))

         !         find the total quantity of material on various forms of
         !         sediment

         RSqal(4, i) = 0.0
         RSqal(8, i) = 0.0
         RSqal(12, i) = 0.0

         DO j = 1, 3
            RSqal(j, i) = SQal(j, i) * RSed(j)
            RSqal(j + 4, i) = SQal(j + 3, i) * RSed(j + 3)
            RSqal(j + 8, i) = RSqal(j, i) + RSqal(j + 4, i)
            RSqal(4, i) = RSqal(4, i) + RSqal(j, i)
            RSqal(8, i) = RSqal(8, i) + RSqal(j + 4, i)
            RSqal(12, i) = RSqal(12, i) + RSqal(j + 8, i)
         END DO

      ELSE
         !         qual not sediment-associated
         RSqal(12, i) = 0.0
      END IF

      !       find total quantity of qual in the rchres
      RRqal(i) = RDqal(i) + RSqal(12, i)
      GQst(i, 1) = RRqal(i)

   END DO

   !     find values for global flags

   !     gqalfg indicates whether any qual undergoes each of the decay
   !     processes or is sediment-associated

   DO k = 1, 7
      GQalfg(k) = 0
      DO i = 1, NGqual
         IF (QAlfg(k, i) == 1) GQalfg(k) = 1
      END DO
   END DO

   !     qalgfg indicates whether a qual undergoes any of the 6 decay
   !     processes
   DO i = 1, NGqual
      QAlgfg(i) = 0
      DO k = 1, 6
         IF (QAlfg(k, i) == 1) QAlgfg(i) = 1
      END DO
   END DO

   !     gdaufg indicates whether any constituent is
   !     a "daughter" compound through each of the 6 possible decay
   !     processes

   DO k = 1, 6
      GDaufg(k) = 0
      DO i = 1, NGqual
         IF (GQpm2(k, i) == 1) GDaufg(k) = 1
      END DO
   END DO

   !     daugfg indicates whether or not a given qual is a daughter
   !     compound
   DO i = 1, NGqual
      DAugfg(i) = 0
      DO k = 1, 6
         IF (GQpm2(k, i) == 1) DAugfg(i) = 1
      END DO
   END DO

   !     get initial value for all inputs which can be constant,
   !     vary monthly, or be a time series-some might be over-ridden by
   !     monthly values or time series

   !     table-type gq-values
   i2 = 55
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, rval(1))

   TWat = rval(1)
   PHval = rval(2)
   ROc = rval(3)
   CLd = rval(4)
   SDcnc = rval(5)
   PHy = rval(6)

   IF (TEmpfg == 3) THEN
      !       table-type mon-watemp
      i2 = 56
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, TEmpm(1))
   END IF

   IF (GQalfg(1) == 1 .AND. PHflag == 3) THEN
      !       table-type mon-phval
      i2 = 94
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, PHvalm(1))
   END IF

   IF (GQalfg(2) == 1 .AND. ROxfg == 3) THEN
      !       table-type mon-roxygen
      i2 = 57
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ROcm(1))
   END IF

   IF (GQalfg(3) == 1) THEN
      !       one or more quals undergoes photolysis-get required input

      !       table-type gq-alpha
      i2 = 58
      i4 = 18
      CALL rtable(i2, i1, i4, UUnits, ALph(1))

      !       table-type gq-gamma
      i2 = 59
      i4 = 18
      CALL rtable(i2, i1, i4, UUnits, GAmm(1))

      !       table-type gq-delta
      i2 = 60
      i4 = 18
      CALL rtable(i2, i1, i4, UUnits, DEl(1))

      !       table-type gq-cldfact
      i2 = 61
      i4 = 18
      CALL rtable(i2, i1, i4, UUnits, KCld(1))

      !       get any monthly values needed for photolysis

      !       table-type mon-cloud
      i2 = 62
      i4 = 12
      IF (CLdfg == 3) CALL rtable(i2, i1, i4, UUnits, CLdm(1))

      !       table-type mon-sedconc
      i2 = 63
      i4 = 12
      IF (SDfg == 3) CALL rtable(i2, i1, i4, UUnits, SDcncm(1))

      !       table-type mon-phyto
      i2 = 64
      i4 = 12
      IF (PHytfg == 3) CALL rtable(i2, i1, i4, UUnits, PHym(1))

      !       table-type surf-exposed

      IF (HTfg == 0) THEN
         i2 = 97
         i4 = 1
         CALL rtable(i2, i1, i4, UUnits, rval(1))
         CFsaex = rval(1)
      END IF

      !       fact1 is a pre-calculated value used in photolysis simulation
      FAct1 = CFsaex * DElt60 / 24.0

      !       decide which set of light data to use
      jcitmp = LAt
      light = (iabs(jcitmp) + 5) / 10

      !       no table for equation, so use 10 deg table
      IF (light == 0) light = 1

      !       read the light data- 9 values to a line,
      sgrp = 50 + light
      initfg = 1
      DO l = 1, 4
         clen = 80
         CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
         READ(chstr, 99001)(LIt(k, l), k = 1, 9)
         initfg = 0
         clen = 80
         CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
         READ(chstr, 99001)(LIt(k, l), k = 10, 18)
      END DO

      !       determine which season (set) of data to start with
      LItfg = 0

      !       look one time-step ahead to see which "month" to use,
      !       because we might be on a month boundary, in which case
      !       datim will contain the earlier month

      idelt = INT(DElt, KIND=KIND(idelt))
      DO i = 1, 5
         newdat(i) = DAtim(i)
      END DO

      CALL addtim(idelt, NDay(1), PIvl, PYrend, newdat(1), idum1, idum2, idum3, idum4, idum5, &
            & idum6, idum7, idum8)

      newmo = newdat(2)
      LSet = newmo / 3
      IF (LSet == 0) LSet = 4

      !       southern hemisphere is 2 seasons out of phase

      IF (LAt < 0) THEN
         LSet = LSet + 2
         IF (LSet > 4) LSet = LSet - 4
      END IF

   END IF

   IF (GQalfg(4) == 1) THEN
      !       one or more constituents undergoes volatilization
      !       process- input required to compute reaeration coefficient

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

   !     process tables specifying relationship between
   !     "parent" and "daughter" compounds
   100 subk = 0

   DO k = 1, 6
      IF (GDaufg(k) == 1) THEN

         !         table-type gq-daughter
         IF (OUtlev > 2) THEN
            WRITE(MEssu, 99003) k
            99003 FORMAT(/, " MATRIX OF PARENT/DAUGHTER COEFFICIENTS FOR", " DECAY PROCESS NO.", i5)
         END IF
         subk = subk + 1
         i2 = 65
         !         read ngqual rows of mxgqal each - in case using old 3-row table
         i4 = NGqual * MXGQAL
         CALL rtable(i2, subk, i4, UUnits, C(1, 1, k))
      END IF
   END DO

   IF (GQalfg(7) == 1) THEN
      !       one or more quals are sediment-associated
      IF (SEdfg == 0) THEN
         !         section sedtrn not active
         CALL omsti(RChno)
         sgrp = 11
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   IF (HYdrfg == 1 .OR. HYdrfg == 2) THEN
      !       check that required options in section hydr have been selected
      IF (GQalfg(3) == 1 .AND. AUx1fg == 0) THEN
         !         error-simulation of photolysis requires aux1fg to be on to
         !         calculate average depth
         sgrp = 12
         CALL omsti(RChno)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      IF (GQalfg(4) == 1) THEN
         IF (LKfg == 0) THEN
            IF (AUx2fg == 0) THEN
               !             error-simulation of volatilization
               !             in a free flowing stream requires aux3fg on
               sgrp = 13
               CALL omsti(RChno)
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
         ELSE IF (AUx1fg == 0) THEN
            !             error-simulation of volatilization in a lake requires
            !             aux1fg on to calculate average depth
            sgrp = 14
            CALL omsti(RChno)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END IF
   END IF

   !     determine how many records the osv requires
   Osvrec = max(Osvrec, 40)

   !       need some variables in section oxrx, so osv
   !       must include it
   IF (GQalfg(4) == 1) Osvrec = max(Osvrec, 40)

   !       will need variables phyto and pyfp, so include
   !       section plank in osv
   IF (GQalfg(3) == 1 .AND. PHytfg == 1) Osvrec = max(Osvrec, 44)

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99004)
      99004 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION GQUAL")
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(9F8.0)

END SUBROUTINE pgqual


SUBROUTINE gqual
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhgq, ONLY: &
         addcpm, &
         adpm, &
         adqal, &
         alph, &
         avdep, &
         avdfp, &
         avvel, &
         avvfp, &
         bio, &
         biofp, &
         biom, &
         biopm, &
         c, &
         ccfp, &
         cfgas, &
         cforea, &
         cld, &
         cldfg, &
         cldm, &
         cloud, &
         conv, &
         datim, &
         day, &
         dayfg, &
         ddqal, &
         del, &
         delt60, &
         delth, &
         delts, &
         depscr, &
         dqal, &
         dsqal, &
         emonfg, &
         eovol, &
         erovol, &
         expred, &
         exprev, &
         fact1, &
         gamm, &
         genpm, &
         gqacfp, &
         gqacnm, &
         gqaddr, &
         gqadep, &
         gqadfg, &
         gqadwt, &
         gqaffp, &
         gqafxm, &
         gqalfg, &
         gqecnt, &
         gqfg, &
         gqid, &
         gqif1x, &
         gqif2x, &
         gqpm2, &
         gqst, &
         hr, &
         htfg, &
         hydpm, &
         hydrfg, &
         idqal, &
         isqal, &
         ivl1, &
         kcld, &
         korea, &
         len, &
         lit, &
         litfg, &
         lkfg, &
         lset, &
         messu, &
         mon, &
         msgfl, &
         mxgqal, &
         ndays, &
         nexits, &
         ngqual, &
         nxtmon, &
         odqal, &
         osed, &
         osqal, &
         pdqal, &
         ph, &
         phfg, &
         phflag, &
         photpm, &
         phval, &
         phvalm, &
         phvfp, &
         phy, &
         phyfg, &
         phym, &
         phytfg, &
         phyto, &
         plkfg, &
         prec, &
         precfp, &
         pyfp, &
         qalfg, &
         rchno, &
         rdqal, &
         reak, &
         reakt, &
         reamfg, &
         roc, &
         rocfp, &
         rocm, &
         rodqal, &
         rosed, &
         rosqal, &
         roxfg, &
         roxpm, &
         rrqal, &
         rsed, &
         rsqal, &
         safp, &
         sarea, &
         sdcnc, &
         sdcncm, &
         sdfg, &
         sedfg, &
         sovol, &
         sqal, &
         sqdec, &
         srovol, &
         ssed, &
         ssedfp, &
         stcor, &
         tcginv, &
         tempfg, &
         tempm, &
         tiqal, &
         toqal, &
         tosqal, &
         troqal, &
         tw, &
         twat, &
         twfp, &
         uunits, &
         vol, &
         vols, &
         wdfp, &
         wind
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the behavior of a generalized quality constituent

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, avdepe, avdepm, avvele, cldl, expnt, gqadcn, gqadfx, indqal, kl, tmpdqal, tmpsqal1, &
         & tmpsqal2, tmpsqal3, tmpsqal4, tmpsqal5, tmpsqal6, tw20, volsp
   REAL(KIND=REAL64), DIMENSION(MXGQAL) :: dpdqal
   REAL, DIMENSION(18) :: fact2
   INTEGER :: flgval, fpt, i, idmk, itobe, j, k, l, n, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "GQUAL "/

   !  + + + EXTERNALS + + +
   EXTERNAL adecay, adsdes, advect, advqal, copyr, ddecay, hreqts, oxrea

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     single precision version of vol
   volsp = REAL(VOl, KIND=KIND(volsp))

   !     get any time series normally supplied by other active module
   !     sections

   IF (HYdrfg == 0) THEN
      !       read in "hydraulics" time series
      !THJ        AVDEP= PAD(AVDFP + IVL1)
      reqfg = 3
      tsnam = "AVDEP "
      CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVdep)
      !       it is obtained directly from section hydr
   END IF

   IF (UUnits == 1) THEN
      !       english to metric
      avdepm = AVdep * 0.3048
      avdepe = AVdep
   ELSE
      !       metric to english
      avdepm = AVdep
      avdepe = AVdep * 3.28
   END IF
   IF (GQalfg(1) == 1) THEN
      !       doing hydrolysis- we need ph data

      !       casentry phflag
      SELECT CASE (PHflag)
      CASE (1)
      CASE (2)
         GOTO 100
      CASE (3)

         !       case 3
         !         12 user-supplied monthly values

         !           interpolate a new value
         IF (DAyfg == 1) PHval = dayval(PHvalm(MOn), PHvalm(NXtmon), DAy, NDays)
         GOTO 100
      END SELECT

      !       case 1
      !         time series
      IF (PHfg == 1) THEN
         !           use value computed in last time step
         PHval = PH
      ELSE
         !           need an input time series
         !THJ            PHVAL= PAD(PHVFP + IVL1)
         reqfg = 5
         tsnam = "PHVAL "
         msecnm = "PHCARB"
         opfgnm = "PHFLAG"
         CALL hreqts(PHvfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, PHflag, PHval)

         !       case 2
         !         user-supplied value, read in by run interpreter
      END IF

      !       endcase
   END IF

   !     get water temp data

   !     casentry tempfg
   100 SELECT CASE (TEmpfg)
   CASE (1)
   CASE (2)
      GOTO 200
   CASE (3)

      !     case 3
      !       12 user-supplied monthly values

      !         interpolate a new value
      IF (DAyfg == 1) TWat = dayval(TEmpm(MOn), TEmpm(NXtmon), DAy, NDays)
      GOTO 200
   END SELECT

   !     case 1
   !       time series

   IF (HTfg/=1) THEN
      !         use value computed by section htrch
      !         input time series required
      !THJ          TW= PAD(TWFP + IVL1)
      reqfg = 5
      tsnam = "TW    "
      msecnm = "HTRCH "
      opfgnm = "TEMPFG"
      CALL hreqts(TWfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, TEmpfg, TW)
   END IF

   !     case 2
   !       user-supplied value, read in by run interpreter
   TWat = TW

   !     endcase

   !     this number is used to adjust reaction rates for temperature
   200 tw20 = TWat - 20.0

   !     tw20 may be required for bed decay of qual even if tw is
   !     undefined (due to vol=0.0)
   IF (TWat <= -10.0) tw20 = 0.0

   !     correct unrealistically high values of tw calculated in htrch
   IF (TWat >= 50.0) tw20 = 30.0

   IF (GQalfg(2) == 1) THEN
      !       one or more constituents undergo oxidation by free radical
      !       processes

      !       casentry roxfg
      SELECT CASE (ROxfg)
      CASE (1)
      CASE (2)
         GOTO 300
      CASE (3)

         !       case 3
         !         12 user-supplied values

         !           interpolate a new value
         IF (DAyfg == 1) ROc = dayval(ROcm(MOn), ROcm(NXtmon), DAy, NDays)
         GOTO 300
      END SELECT

      !       case 1
      !         time series
      !THJ          ROC= PAD(ROCFP + IVL1)
      reqfg = 4
      tsnam = "ROC   "
      opfgnm = "ROXFG "

      !       case 2
      !         user-supplied value, read in by the run interpreter
      CALL hreqts(ROcfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, ROxfg, ROc)

      !       endcase
   END IF

   300 IF (GQalfg(3) == 1) THEN
      !       one or more constituents undergoes photolysis decay

      IF (LItfg == 1) THEN
         !         we need the next set of light data
         LSet = LSet + 1
         IF (LSet > 4) LSet = 1
      END IF

      IF (EMonfg/=1) THEN
         LItfg = 0
         !         this is the last time step in the present month- check if
         !         we will start a new season on next time step

      ELSE IF (NXtmon / 3/=MOn / 3) THEN
         LItfg = 1
      ELSE
         LItfg = 0

      END IF

      !       casentry sdfg
      SELECT CASE (SDfg)
      CASE (1)
      CASE (2)
         GOTO 350
      CASE (3)

         !       case 3
         !         12 user-supplied values

         !           interpolate a new value
         IF (DAyfg == 1) SDcnc = dayval(SDcncm(MOn), SDcncm(NXtmon), DAy, NDays)
         GOTO 350
      END SELECT

      !       case 1
      !         use time series for sediment conc

      IF (SEdfg > 0) THEN
         !           use value computed in section sedtrn
         SDcnc = SSed(4)
      ELSE
         !           read from the scratch pad
         !THJ            SSED(4)= PAD(SSEDFP(4) + IVL1)
         reqfg = 5
         tsnam = "SSED  "
         tssub(1) = 4
         msecnm = "SEDTRN"
         opfgnm = "SDFG  "
         CALL hreqts(SSedfp(4), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, SDfg, SSed(4))
         tssub(1) = 1
         SDcnc = SSed(4)

         !       case 2
         !         user-supplied value, read by run interpreter
      END IF

      !       endcase

      !       casentry phytfg
      350 SELECT CASE (PHytfg)
      CASE (1)
      CASE (2)
         GOTO 400
      CASE (3)

         !       case 3
         !         12 user-supplied values

         !           interpolate a new value
         IF (DAyfg == 1) PHy = dayval(PHym(MOn), PHym(NXtmon), DAy, NDays)
         GOTO 400
      END SELECT

      !       case 1
      !         use time series for phyto
      IF (PLkfg <= 0) THEN
         !THJ            PHYTO= PAD(PYFP + IVL1)
         reqfg = 5
         tsnam = "PHYTO "
         msecnm = "PLANK "
         opfgnm = "PHYTFG"
         CALL hreqts(PYfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, PHytfg, PHyto)

      ELSE IF (PHyfg/=1) THEN
         !             use last simulated value
         !             read from scratch pad
         !THJ              PHYTO= PAD(PYFP + IVL1)
         reqfg = 4
         tsnam = "PHYTO "
         opfgnm = "PHYTFG"
         CALL hreqts(PYfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, PHytfg, PHyto)

      END IF

      PHy = PHyto

      !       case 2
      !         single user-supplied value, read by run interpreter
      IF (PHy < 0.0) PHy = 0.0

      !       endcase

      !       casentry cldfg
      400 SELECT CASE (CLdfg)
      CASE (1)
      CASE (2)
         GOTO 450
      CASE (3)

         !       case 3
         !         12 user-supplied values

         !           interpolate a new value
         IF (DAyfg == 1) CLd = dayval(CLdm(MOn), CLdm(NXtmon), DAy, NDays)
         GOTO 450
      END SELECT

      !       case 1
      !         use time series
      !THJ          CLOUD= PAD(CCFP + IVL1)
      reqfg = 4
      tsnam = "CLOUD "
      opfgnm = "CLDFG "
      CALL hreqts(CCfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, CLdfg, CLoud)

      !       case 2
      !         single user-supplied value, read by run interpreter
      CLd = CLoud

      !       endcase

      450 IF (avdepe > 0.17) THEN
         !         depth of water in rchres is greater than two inches -
         !         consider photolysis; this criteria will also be applied
         !         to other decay processes

         DO l = 1, 18

            !           evaluate the light extinction exponent- 2.76*klamda*d
            kl = ALph(l) + GAmm(l) * SDcnc + DEl(l) * PHy
            expnt = 2.76 * kl * avdepm * 100.0

            !           evaluate the cloud factor
            cldl = (10.0 - CLd * KCld(l)) / 10.0

            IF (expnt <= -20.0) expnt = -20.0
            IF (expnt >= 20.0) expnt = 20.0
            !           evaluate the precalculated factors fact2
            fact2(l) = cldl * LIt(l, LSet) * (1.0 - exp(-expnt)) / expnt

         END DO

         !         depth of water in rchres is less than two inches -
         !         photolysis is not considered
      END IF

   END IF

   IF (GQalfg(4) == 1) THEN
      !       prepare to simulate volatilization by finding the oxygen
      !       reaeration coefficient

      IF (LKfg == 1) THEN
         !         get wind movement
         !BRB      WIND= PAD(WDFP + IVL1)
         reqfg = 4
         tsnam = "WIND  "
         opfgnm = "LKFG  "
         CALL hreqts(WDfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, LKfg, WInd)
         IF (HYdrfg == 0) THEN
            !THJ            AVDEP= PAD(AVDFP + IVL1)
            reqfg = 5
            tsnam = "AVDEP "
            msecnm = "HYDR  "
            opfgnm = "LKFG  "
            CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, LKfg, AVdep)
         END IF
         !         water body is not a lake

      ELSE IF (HYdrfg == 0) THEN
         IF (REamfg > 1) THEN
            !THJ              AVDEP= PAD(AVDFP + IVL1)
            reqfg = 5
            tsnam = "AVDEP "
            msecnm = "HYDR  "
            opfgnm = "REAMFG"
            CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, REamfg, AVdep)
         END IF
         !THJ            AVVEL= PAD(AVVFP + IVL1)
         reqfg = 5
         tsnam = "AVVEL "
         msecnm = "HYDR  "
         opfgnm = "LKFG  "
         CALL hreqts(AVvfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, LKfg, AVvel)
      END IF

      IF (UUnits == 1) THEN
         avdepe = AVdep
         avvele = AVvel
      ELSE
         avdepe = AVdep * 3.28
         avvele = AVvel * 3.28
      END IF

      !         rchres depth is sufficient to consider volatilization

      !         compute oxygen reaeration rate-korea

      !         rchres depth is not sufficient to consider volatilization
      IF (avdepe > 0.17) CALL oxrea(LKfg, WInd, CForea, avvele, avdepe, TCginv, REamfg, REak, &
            & REakt, EXpred, EXprev, LEn, DElth, TWat, DElts, DElt60, &
            & UUnits, KOrea)

   END IF

   IF (PRecfp >= 1) THEN
      !       precipitation is input
      PRec = PAd(PRecfp + IVl1)
   ELSE
      !       no precipitation
      PRec = 0.0
   END IF
   IF (HYdrfg == 0) THEN
      !       section hydr is inactive, so sarea must be on the pad
      !THJ        SAREA= PAD(SAFP+IVL1)
      reqfg = 3
      tsnam = "SAREA "
      CALL hreqts(SAfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SArea)
   END IF

   !     main loop-simulate each quality constituent

   DO i = 1, NGqual

      IF (GQfg == 2 .AND. avdepe < STcor) THEN
         !         water level is low and using option, save conc for later
         tmpdqal = DQal(i)
         tmpsqal1 = SQal(1, i)
         tmpsqal2 = SQal(2, i)
         tmpsqal3 = SQal(3, i)
         tmpsqal4 = SQal(4, i)
         tmpsqal5 = SQal(5, i)
         tmpsqal6 = SQal(6, i)
      END IF

      !       get data on inflow of dissolved material
      fpt = GQif1x(i)

      IF (fpt > 0) THEN
         a = PAd(fpt + IVl1)
         !         convert to internal "concentration" units
         IDqal(i) = a * COnv(i)
      ELSE
         IDqal(i) = 0.0
      END IF

      !       compute atmospheric deposition influx
      n = 2 * (i - 1) + 1
      !       dry deposition
      IF (GQadfg(n) <= -1) THEN
         !THJ          GQADDR(I)= SAREA*CONV(I)*PAD(GQAFFP(I)+IVL1)
         reqfg = 4
         tsnam = "GQADFX"
         tssub(1) = i
         opfgnm = "GQADFG"
         CALL hreqts(GQaffp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, GQadfg(n), gqadfx)
         GQaddr(i) = SArea * COnv(i) * gqadfx
      ELSE IF (GQadfg(n) >= 1) THEN
         GQaddr(i) = SArea * COnv(i) * dayval(GQafxm(MOn, i), GQafxm(NXtmon, i), DAy, NDays)
      ELSE
         GQaddr(i) = 0.0
      END IF
      !       wet deposition
      IF (GQadfg(n + 1) <= -1) THEN
         !THJ          GQADWT(I)= PREC*SAREA*PAD(GQACFP(I)+IVL1)
         reqfg = 4
         tsnam = "GQADCN"
         tssub(1) = i
         opfgnm = "GQADFG"
         CALL hreqts(GQacfp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, GQadfg(n + 1), gqadcn)
         GQadwt(i) = PRec * SArea * gqadcn
      ELSE IF (GQadfg(n + 1) >= 1) THEN
         GQadwt(i) = PRec * SArea * dayval(GQacnm(MOn, i), GQacnm(NXtmon, i), DAy, NDays)
      ELSE
         GQadwt(i) = 0.0
      END IF
      GQadep(i) = GQaddr(i) + GQadwt(i)

      indqal = IDqal(i) + GQadep(i)

      !       simulate advection of dissolved material

      dpdqal(i) = DQal(i)

      CALL advect(indqal, VOls, SRovol, VOl, ERovol, SOvol(1), EOvol(1), NExits, dpdqal(i), &
            & ROdqal(i), ODqal(1, i))

      DQal(i) = REAL(dpdqal(i), KIND=KIND(DQal(i)))

      !       get biomass input, if required (for degradation)
      IF (QAlfg(5, i) == 1) THEN

         !         casentry gqpm2(7,i)
         idmk = GQpm2(7, i)
         SELECT CASE (idmk)
         CASE (1)
         CASE (2)
            GOTO 500
         CASE (3)

            !         case 3
            !           12 user-supplied values

            !             interpolate a new value
            IF (DAyfg == 1) BIo(i) = dayval(BIom(MOn, i), BIom(NXtmon, i), DAy, NDays)
            GOTO 500
         END SELECT
         !         specifies source of biomass data

         !         case 1
         !           input time series-read from scratch pad
         !THJ            BIO(I)= PAD(BIOFP(I) + IVL1)
         reqfg = 4
         tsnam = "BIO   "
         tssub(1) = i
         opfgnm = "GQPM27"
         CALL hreqts(BIofp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, idmk, BIo(i))

         !         case 2
         !           single user-supplied value-read by run interpreter
         tssub(1) = 1
         !         endcase
      END IF

      500 IF (avdepe > 0.17) THEN
         !         simulate decay of dissolved material

         CALL ddecay(QAlfg(1, i), tw20, HYdpm(1, i), PHval, ROxpm(1, i), ROc, fact2(1), FAct1, &
               & PHotpm(1, i), KOrea, CFgas(i), BIopm(1, i), BIo(i), GEnpm(1, i), volsp, DQal(i), &
               & HR, DElt60, DDqal(1, i))

         PDqal(i) = 0.0

         DO k = 1, 6

            IF (GQpm2(k, i) == 1) THEN
               !             this compound is a "daughter"-compute the contribution
               !             to it from its "parent(s)"

               itobe = i - 1
               DO j = 1, itobe
                  PDqal(i) = PDqal(i) + DDqal(k, j) * C(i, j, k)
               END DO
            END IF

         END DO

         !         update the concentration to account for decay and for input
         !         from decay of "parents"- units are conc/l
         DQal(i) = DQal(i) + (PDqal(i) - DDqal(7, i)) / volsp

      ELSE
         !         rchres depth is less than two inches - dissolved decay
         !         is not considered
         DO l = 1, 7
            DDqal(l, i) = 0.0
         END DO
         PDqal(i) = 0.0
      END IF

      IF (QAlfg(7, i) == 1) THEN
         !         this constituent is associated with sediment

         !         zero the accumulators
         ISqal(4, i) = 0.0
         DSqal(4, i) = 0.0
         ROsqal(4, i) = 0.0
         IF (NExits > 1) THEN
            DO n = 1, NExits
               TOsqal(n, i) = 0.0
            END DO
         END IF

         !         repeat for each sediment size fraction
         DO j = 1, 3
            !           get data on inflow of sediment-associated material
            fpt = GQif2x(j, i)

            IF (fpt > 0) THEN
               ISqal(j, i) = PAd(fpt + IVl1) * COnv(i)
            ELSE
               ISqal(j, i) = 0.0
            END IF

            !           advect this material, including calculation of deposition
            !           and scour

            CALL advqal(ISqal(j, i), RSed(j), RSed(j + 3), DEpscr(j), ROsed(j), OSed(1, j), NExits,&
                  & RChno, MEssu, MSgfl, DAtim, GQid(1, i), j, RSqal(j, i), RSqal(j + 4, i), &
                  & GQecnt(1), SQal(j, i), SQal(j + 3, i), DSqal(j, i), ROsqal(j, i), OSqal(1, j, i&
                  ))

            ISqal(4, i) = ISqal(4, i) + ISqal(j, i)
            DSqal(4, i) = DSqal(4, i) + DSqal(j, i)
            ROsqal(4, i) = ROsqal(4, i) + ROsqal(j, i)
            IF (NExits > 1) THEN
               DO n = 1, NExits
                  TOsqal(n, i) = TOsqal(n, i) + OSqal(n, j, i)
               END DO
            END IF

         END DO

         TIqal(i) = IDqal(i) + ISqal(4, i)
         TRoqal(i) = ROdqal(i) + ROsqal(4, i)
         IF (NExits > 1) THEN
            DO n = 1, NExits
               TOqal(n, i) = ODqal(n, i) + TOsqal(n, i)
            END DO
         END IF

         IF (avdepe > 0.17) THEN
            !           simulate decay on suspended sediment

            CALL adecay(ADdcpm(1, i), tw20, RSed(1), SQal((1), i), SQdec((1), i))

         ELSE
            !           rchres depth is less than two inches - decay of qual
            !           associated with suspended sediment is not considered
            DO l = 1, 3
               SQdec(l, i) = 0.0
            END DO
         END IF

         !         simulate decay on bed sediment

         CALL adecay(ADdcpm(3, i), tw20, RSed(4), SQal((4), i), SQdec((4), i))

         !         get total decay
         SQdec(7, i) = 0.0
         DO k = 1, 6
            SQdec(7, i) = SQdec(7, i) + SQdec(k, i)
         END DO

         IF (avdepe > 0.17) THEN
            !           simulate exchange due to adsorption and desorption

            CALL adsdes(volsp, RSed(1), ADpm(1, 1, i), tw20, DQal(i), SQal(1, i), ADqal(1, i))

         ELSE
            !           rchres depth is less than two inches - adsorption and
            !           desorption of qual is not considered
            DO l = 1, 7
               ADqal(l, i) = 0.0
            END DO
         END IF

         !         find total quantity of material on various forms of sediment
         RSqal(4, i) = 0.0
         RSqal(8, i) = 0.0
         RSqal(12, i) = 0.0

         DO j = 1, 3
            RSqal(j, i) = SQal(j, i) * RSed(j)
            RSqal(j + 4, i) = SQal(j + 3, i) * RSed(j + 3)
            RSqal(j + 8, i) = RSqal(j, i) + RSqal(j + 4, i)
            RSqal(4, i) = RSqal(4, i) + RSqal(j, i)
            RSqal(8, i) = RSqal(8, i) + RSqal(j + 4, i)
            RSqal(12, i) = RSqal(12, i) + RSqal(j + 8, i)
         END DO

      ELSE
         !         qual constituent not associated with sediment-total just
         !         above should have been set to zero by run interpreter
         TIqal(i) = IDqal(i)
         TRoqal(i) = ROdqal(i)
         IF (NExits > 1) THEN
            DO n = 1, NExits
               TOqal(n, i) = ODqal(n, i)
            END DO
         END IF
      END IF

      !       find total quantity of qual in rchres
      RDqal(i) = DQal(i) * volsp

      IF (QAlfg(7, i) == 1) THEN
         RRqal(i) = RDqal(i) + RSqal(12, i)
      ELSE
         RRqal(i) = RDqal(i)
      END IF
      GQst(i, 1) = RRqal(i)

      IF (GQfg == 2 .AND. avdepe < STcor) THEN
         !         water level is low and using option
         !         use previous concentration
         DQal(i) = tmpdqal
         SQal(1, i) = tmpsqal1
         SQal(2, i) = tmpsqal2
         SQal(3, i) = tmpsqal3
         SQal(4, i) = tmpsqal4
         SQal(5, i) = tmpsqal5
         SQal(6, i) = tmpsqal6
      END IF

   END DO

END SUBROUTINE gqual


!     4.2(3).6.3

SUBROUTINE adecay(Addcpm, Tw20, Rsed, Sqal, Sqdec)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate decay of material in adsorbed state

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN), DIMENSION(2) :: Addcpm
   REAL, INTENT(IN) :: Tw20
   REAL, INTENT(IN), DIMENSION(3) :: Rsed
   REAL, INTENT(INOUT), DIMENSION(3) :: Sqal
   REAL, INTENT(OUT), DIMENSION(3) :: Sqdec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ADDCPM - ???
   !     TW20   - ???
   !     RSED   - ???
   !     SQAL   - ???
   !     SQDEC  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dconc, dk, fact
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Addcpm(1) > 0.0) THEN
      !       calculate temp-adjusted decay rate
      dk = Addcpm(1) * Addcpm(2)**Tw20
      fact = 1.0 - exp(-dk)

      DO i = 1, 3
         !         particle size loop
         IF (Sqal(i) > 1.0E-30) THEN
            dconc = Sqal(i) * fact
            Sqal(i) = Sqal(i) - dconc
            Sqdec(i) = dconc * Rsed(i)
         ELSE
            Sqdec(i) = 0.0
         END IF
      END DO

   ELSE

      DO i = 1, 3
         Sqdec(i) = 0.0
      END DO

   END IF

END SUBROUTINE adecay


!     4.2(3).6.4

SUBROUTINE adsdes(Vol, Rsed, Adpm, Tw20, Dqal, Sqal, Adqal)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate exchange of a constituent between the dissolved
   !     state and adsorbed state-note that 6 adsorption site classes are
   !     considered: 1- suspended sand  2- susp. silt  3- susp. clay
   !     4- bed sand  5- bed silt  6- bed clay

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Vol
   REAL, INTENT(IN), DIMENSION(6) :: Rsed
   REAL, INTENT(IN), DIMENSION(6, 3) :: Adpm
   REAL, INTENT(IN) :: Tw20
   REAL, INTENT(INOUT) :: Dqal
   REAL, INTENT(INOUT), DIMENSION(6) :: Sqal
   REAL, INTENT(INOUT), DIMENSION(7) :: Adqal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOL    - volume of water in reach above bed
   !     RSED   - ???
   !     ADPM   - ???
   !     TW20   - ???
   !     DQAL   - ???
   !     SQAL   - ???
   !     ADQAL  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL, DIMENSION(6) :: ainv, cainv
   REAL :: akj, denom, num, temp
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Vol > 0.0) THEN
      !       adsorption/desorption can take place

      !       first find the new dissolved conc.
      num = Vol * Dqal
      denom = Vol

      DO j = 1, 6

         IF (Rsed(j) > 0.0) THEN
            !           this sediment class is present-evaluate terms due to it

            !           transfer rate, corrected for water temp
            akj = Adpm(j, 2) * Adpm(j, 3)**Tw20
            temp = 1.0 / (1.0 + akj)

            !           calculate 1/a and c/a
            ainv(j) = akj * Adpm(j, 1) * temp
            cainv(j) = Sqal(j) * temp

            !           accumulate terms for numerator and denominator
            !           in dqal equation
            num = num + (Sqal(j) - cainv(j)) * Rsed(j)
            denom = denom + Rsed(j) * ainv(j)
         END IF

      END DO

      !       calculate new dissolved concentration-units are conc/l
      Dqal = num / denom

      !       calculate new conc on each sed class and the corresponding
      !       adsorption/desorption flux
      Adqal(7) = 0.0

      DO j = 1, 6

         IF (Rsed(j) > 0.0) THEN
            !           this sediment class is present-calculate data
            !           pertaining to it

            !           new concentration
            temp = cainv(j) + Dqal * ainv(j)

            !           quantity of material transferred
            Adqal(j) = (temp - Sqal(j)) * Rsed(j)
            Sqal(j) = temp

            !           accumulate total adsorption/desorption flux
            Adqal(7) = Adqal(7) + Adqal(j)

         ELSE
            !           this sediment class is absent
            Adqal(j) = 0.0
            !           sqal(j) is unchanged-"undefined"
         END IF
      END DO

   ELSE
      !       no water, no adsorption/desorption

      DO j = 1, 7
         Adqal(j) = 0.0
         !         sqal(1 thru 3) and dqal should already have been set to
         !         undefined values
      END DO

   END IF

END SUBROUTINE adsdes


!     4.2(3).6.2

SUBROUTINE advqal(Isqal, Rsed, Bsed, Depscr, Rosed, Osed, Nexits, Rchno, Messu, Msgfl, Datim, &
      & Gqid, J, Rsqals, Rbqals, Ecnt, Sqal, Bqal, Dsqal, Rosqal, Osqal)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the advective processes, including deposition and
   !     scour for the quality constituent attached to one sediment size
   !     fraction

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Isqal
   REAL, INTENT(IN) :: Rsed
   REAL, INTENT(IN) :: Bsed
   REAL, INTENT(IN) :: Depscr
   REAL, INTENT(IN) :: Rosed
   REAL, INTENT(IN), DIMENSION(5) :: Osed
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN), DIMENSION(5) :: Gqid
   INTEGER, INTENT(IN) :: J
   REAL, INTENT(IN) :: Rsqals
   REAL, INTENT(IN) :: Rbqals
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Ecnt
   REAL, INTENT(INOUT) :: Sqal
   REAL, INTENT(INOUT) :: Bqal
   REAL, INTENT(INOUT) :: Dsqal
   REAL, INTENT(INOUT) :: Rosqal
   REAL, INTENT(OUT), DIMENSION(5) :: Osqal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ISQAL  - ???
   !     RSED   - ???
   !     BSED   - ???
   !     DEPSCR - ???
   !     ROSED  - ???
   !     OSED   - ???
   !     NEXITS - number of exits from the operation
   !     RCHNO  - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     GQID   - ???
   !     J      - ???
   !     RSQALS - ???
   !     RBQALS - ???
   !     ECNT   - ???
   !     SQAL   - ???
   !     BQAL   - ???
   !     DSQAL  - ???
   !     ROSQAL - ???
   !     OSQAL  - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   REAL :: denom, rbqal
   INTEGER :: i20, l, n, sclu, sgrp

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omstd, omsti, omstr

   !     + + + HISTORY + + +
   !     4/2007   BRB corrected mass balance errors caused by error in scour calculations

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i20 = 20
   sclu = 346
   IF (Depscr < 0.0) THEN
      !       there was scour during the interval

      IF ((abs(Bsed)) <= 0.0) THEN
         !         bed was scoured "clean"
         Bqal = -1.0E30
         !brb      changed sign of DSQAL; it should be negative for scour; fixed 4/2007
         Dsqal = -1.0 * Rbqals
      ELSE
         !         there is still bed material left
         Bqal = Rbqals / (Bsed - Depscr)
         Dsqal = Bqal * Depscr
      END IF

      !       calculate concentration in suspension-under these conditions,
      !       denominator should never be zero
      Sqal = (Isqal + Rsqals - Dsqal) / (Rsed + Rosed)
      Rosqal = Rosed * Sqal

   ELSE
      !       there was deposition or no scour/deposition
      !       during the interval
      denom = Rsed + Depscr + Rosed

      IF ((abs(denom)) <= 1.0E-30) THEN
         !         there was no sediment in suspension during the interval
         Sqal = -1.0E30
         Rosqal = 0.0
         Dsqal = 0.0

         !         4/5/2016 -- fix below at BRB suggestion, like one in advnut.
         !         fix sed-qal problem caused by very small sediment loads
         !         that are stored in wdm file as zero (due to wdm attribute tolr > 0.0
         !         when adsorbed qal load is not zero;
         !         changed comparison from 0.0 to 1.0e-3; this should not cause
         !         any mass balance errors since the condition is not likely
         !         to exist over a long period and will be insignificant compared to
         !         the total mass over a printout period; note that
         !         1.0e-3 mg*ft3/l is 0.028 mg (a very, very small mass)

         IF ((abs(Isqal)) > 1.0E-3 .OR. (abs(Rsqals)) > 1.0E-3) THEN
            !           error-under these conditions these values should be zero
            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omstr(Isqal)
            CALL omstr(Rsqals)
            WRITE(chstr, 99001) Gqid
            CALL omstc(i20, chstr1)
            CALL omsti(J)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt(1))
         END IF

      ELSE
         !         there was some suspended sediment during the interval

         !         calculate conc on suspended sed
         Sqal = (Isqal + Rsqals) / denom
         Rosqal = Rosed * Sqal
         Dsqal = Depscr * Sqal

         !           rchres ended up without any suspended sediment-revise
         !           value for sqal, but values obtained for rsqal,
         !           rosqal, and dsqal are still ok
         IF ((abs(Rsed)) <= 0.0) Sqal = -1.0E30

      END IF

      !       calculate conditions on the bed

      IF ((abs(Bsed)) <= 0.0) THEN
         !         no bed sediments at end of interval
         Bqal = -1.0E30

         IF ((abs(Dsqal)) > 0.0 .OR. (abs(Rbqals)) > 0.0) THEN
            !           error-under this condition these values should be zero
            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omstr(Dsqal)
            CALL omstr(Rbqals)
            WRITE(chstr, 99001) Gqid
            CALL omstc(i20, chstr1)
            CALL omsti(J)
            sgrp = 2
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt(2))
         END IF

      ELSE
         !         there is bed sediment at the end of the interval
         rbqal = Dsqal + Rbqals
         Bqal = rbqal / Bsed
      END IF

   END IF

   IF (Nexits > 1) THEN
      !       we need to compute outflow through each individual exit

      IF ((abs(Rosed)) <= 0.0) THEN
         !         all zero
         DO l = 1, 5
            Osqal(l) = 0.0
         END DO
      ELSE
         DO n = 1, Nexits
            Osqal(n) = Rosqal * Osed(n) / Rosed
         END DO
      END IF

   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(5A4)

END SUBROUTINE advqal


!     4.2(3).6.1

SUBROUTINE ddecay(Qalfg, Tw20, Hydpm, Phval, Roxpm, Roc, Fact2, Fact1, Photpm, Korea, Cfgas, &
      & Biopm, Bio, Genpm, Volsp, Dqal, Hr, Delt60, Ddqal)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate decay of dissolved constituent

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Qalfg
   REAL, INTENT(IN) :: Tw20
   REAL, INTENT(IN), DIMENSION(4) :: Hydpm
   REAL, INTENT(IN) :: Phval
   REAL, INTENT(IN), DIMENSION(2) :: Roxpm
   REAL, INTENT(IN) :: Roc
   REAL, INTENT(IN), DIMENSION(18) :: Fact2
   REAL, INTENT(IN) :: Fact1
   REAL, INTENT(IN), DIMENSION(20) :: Photpm
   REAL, INTENT(IN) :: Korea
   REAL, INTENT(IN) :: Cfgas
   REAL, INTENT(IN), DIMENSION(2) :: Biopm
   REAL, INTENT(IN) :: Bio
   REAL, INTENT(IN), DIMENSION(2) :: Genpm
   REAL, INTENT(IN) :: Volsp
   REAL, INTENT(IN) :: Dqal
   INTEGER, INTENT(IN) :: Hr
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(INOUT), DIMENSION(7) :: Ddqal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     QALFG  - ???
   !     TW20   - ???
   !     HYDPM  - ???
   !     PHVAL  - ???
   !     ROXPM  - ???
   !     ROC    - ???
   !     FACT2  - ???
   !     FACT1  - ???
   !     PHOTPM - ???
   !     KOREA  - ???
   !     CFGAS  - ???
   !     BIOPM  - ???
   !     BIO    - ???
   !     GENPM  - ???
   !     VOLSP  - ???
   !     DQAL   - ???
   !     HR     - ???
   !     DELT60 - simulation time interval in hours
   !     DDQAL  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fact3, khyd, krox
   INTEGER :: i, l
   REAL, DIMENSION(7) :: k

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dqal > 1.0E-25) THEN
      !       simulate decay

      IF (Qalfg(1) == 1) THEN
         !         simulate hydrolysis
         khyd = Hydpm(1) * 10.0**(-Phval) + Hydpm(2) * 10.0**(Phval - 14.0) + Hydpm(3)
         !         adjust for temperature
         k(1) = khyd * Hydpm(4)**Tw20
      ELSE
         k(1) = 0.0
      END IF

      IF (Qalfg(2) == 1) THEN
         !         simulate oxidation by free radical processes
         krox = Roxpm(1) * Roc
         !         adjust for temperature
         k(2) = krox * Roxpm(2)**Tw20
      ELSE
         k(2) = 0.0
      END IF

      IF (Qalfg(3) == 1) THEN
         !         simulate photolysis
         !         go through summation over 18 wave-length intervals
         fact3 = 0.0

         DO l = 1, 18
            fact3 = fact3 + Fact2(l) * Photpm(l)
         END DO

         k(3) = Fact1 * Photpm(19) * fact3 * Photpm(20)**Tw20
      ELSE
         k(3) = 0.0
      END IF

      IF (Delt60 < 24.0) THEN
         IF (Hr >= 6 .AND. Hr < 18) THEN
            !           it is a daylight hour; photolysis rate is doubled
            !           for this interval
            k(3) = 2.0 * k(3)
         ELSE
            !           it is not a daylight hour; photolysis does not occur
            k(3) = 0.0
         END IF
         !         simulation interval is greater than 24 hours;
         !         no correction is made to photolysis rate to
         !         represent diurnal fluctuation
      END IF

      IF (Qalfg(4) == 1) THEN
         !         simulate volatilization
         k(4) = Korea * Cfgas
      ELSE
         k(4) = 0.0
      END IF

      IF (Qalfg(5) == 1) THEN
         !         simulate biodegradation
         k(5) = Biopm(1) * Bio * Biopm(2)**Tw20
      ELSE
         k(5) = 0.0
      END IF

      IF (Qalfg(6) == 1) THEN
         !         simulate simple first-order decay
         k(6) = Genpm(1) * Genpm(2)**Tw20
      ELSE
         k(6) = 0.0
      END IF

      !       get total decay rate
      k(7) = 0.0

      DO i = 1, 6
         k(7) = k(7) + k(i)
      END DO

      !       calculate the total change in material due to decay-units are
      !       conc*vol/l.ivl
      Ddqal(7) = Dqal * (1.0 - exp(-k(7))) * Volsp

      !       prorate among the individual decay processes- the method used
      !       for proration is linear, which is not strictly correct, but
      !       should be a good approximation under most conditions

      DO i = 1, 6
         IF (k(7) > 0.0) THEN
            Ddqal(i) = k(i) / k(7) * Ddqal(7)
         ELSE
            Ddqal(i) = 0.0
         END IF
      END DO

   ELSE
      !       too little dissolved material to simulate decay
      DO i = 1, 7
         Ddqal(i) = 0.0
      END DO
   END IF

END SUBROUTINE ddecay


!     4.2(3).10.1.5

SUBROUTINE gqacc(Frm, To)
   USE hspf_scratch_crhgq, ONLY: &
         gqcf1, &
         gqcf10, &
         gqcf11, &
         gqcf2, &
         gqcf3, &
         gqcf4, &
         gqcf5, &
         gqcf6, &
         gqcf7, &
         gqcf8, &
         gqcf9, &
         gqif1, &
         gqif2, &
         nexits, &
         ngqual, &
         qalfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in module section gqual for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frm
   INTEGER, INTENT(IN) :: To

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRM    - ???
   !     TO     - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i4, i7, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i4 = 4
   i7 = 7
   DO l = 1, NGqual
      !         handle flux groups dealing with rchres-wide variables

      CALL accvec(i1, GQif1(l, Frm), GQif1(l, To))

      CALL accvec(i1, GQcf1(l, Frm), GQcf1(l, To))

      CALL accvec(i7, GQcf2(1, l, Frm), GQcf2(1, l, To))

      CALL accvec(i1, GQcf3(l, Frm), GQcf3(l, To))

      CALL accvec(i1, GQcf10(l, Frm), GQcf10(l, To))

      CALL accvec(i1, GQcf11(l, Frm), GQcf11(l, To))

      IF (QAlfg(7, l) == 1) THEN
         !           qual is associated with sediment- accumulate
         !           additional fluxes

         CALL accvec(i4, GQcf4(1, l, Frm), GQcf4(1, l, To))

         CALL accvec(i4, GQcf5(1, l, Frm), GQcf5(1, l, To))

         CALL accvec(i7, GQcf6(1, l, Frm), GQcf6(1, l, To))

         CALL accvec(i7, GQcf7(1, l, Frm), GQcf7(1, l, To))

         CALL accvec(i4, GQif2(1, l, Frm), GQif2(1, l, To))

      END IF

      IF (NExits > 1) THEN
         !           handle flux groups dealing with individual exits

         CALL accvec(NExits, GQcf8(1, l, Frm), GQcf8(1, l, To))

         IF (QAlfg(7, l) == 1) THEN
            DO i = 1, 3
               CALL accvec(NExits, GQcf9(1, i, l, Frm), GQcf9(1, i, l, To))
            END DO
         END IF
      END IF
   END DO

END SUBROUTINE gqacc


!     4.2(3).10.2.5

SUBROUTINE gqprt(Lev, Printu, Unitfg, Binu)
   USE hspf_scratch_crhgq, ONLY: &
         bflag, &
         cinv, &
         concid, &
         datim, &
         daugfg, &
         dqal, &
         gqadfg, &
         gqcf1, &
         gqcf10, &
         gqcf11, &
         gqcf2, &
         gqcf3, &
         gqcf4, &
         gqcf5, &
         gqcf6, &
         gqcf7, &
         gqcf8, &
         gqcf9, &
         gqid, &
         gqif1, &
         gqif2, &
         gqst, &
         gqwcnt, &
         messu, &
         msgfl, &
         nexits, &
         ngqual, &
         pflag, &
         qalfg, &
         qalgfg, &
         qtyid, &
         rchno, &
         rdqal, &
         rsqal, &
         sqal
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     materials balance, and print out results
   !     Note:  local arrays have same dimensions as corresponding arraysc
   !       in osv, except for dropping of dimension lev, where applicable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i12, i2, i3, i4, i7, ix, j, jlen, k, n, padfg
   REAL, DIMENSION((74 + (5 * NExits)) * 3) :: aprint
   CHARACTER(16), DIMENSION(7) :: cgqcf2, cgqcf6, cgqcf7
   CHARACTER(16), DIMENSION(4) :: cgqcf4, cgqcf5, cgqcf9, cgqif2
   CHARACTER(256), DIMENSION((74 + (5 * NExits)) * 3) :: chead
   INTEGER, DIMENSION((74 + (5 * NExits)) * 3) :: clen
   CHARACTER(16), DIMENSION(12) :: crsqal
   CHARACTER(16), DIMENSION(6) :: csqal
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL :: facta, gqdif, gqin, padtot, pgcf10, pgcf11, pgqcf1, pgqcf3, pgqif1, pgqst, pgqsts, &
         & prdqal, rzero, totin, totout, totsto
   CHARACTER(20) :: gqname
   REAL, DIMENSION(7) :: pgqcf2, pgqcf6, pgqcf7
   REAL, DIMENSION(4) :: pgqcf4, pgqcf5, pgqif2
   REAL, DIMENSION(5) :: pgqcf8
   REAL, DIMENSION(5, 4) :: pgqcf9
   REAL, DIMENSION(12) :: prsqal
   CHARACTER(16) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, intchr, trnvec

   !     + + + HISTORY + + +
   !     9/2009   BRB corrected mass balance errors caused by error in atmospheric deposition
   ! printout

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i7 = 7
   i12 = 12
   rzero = 0.0

   !     initialize array counter for binary printout
   acnt = 0
   !     store variable
   !     names in local strings for use in building binary headers
   csqal(1) = "-SQAL-SUSPSAND"
   csqal(2) = "-SQAL-SUSPSILT"
   csqal(3) = "-SQAL-SUSPCLAY"
   csqal(4) = "-SQAL-BEDSAND"
   csqal(5) = "-SQAL-BEDSILT"
   csqal(6) = "-SQAL-BEDCLAY"
   crsqal(1) = "-RSQAL-SUSPSAND"
   crsqal(2) = "-RSQAL-SUSPSILT"
   crsqal(3) = "-RSQAL-SUSPCLAY"
   crsqal(4) = "-RSQAL-SUSPTOT"
   crsqal(5) = "-RSQAL-BEDSAND"
   crsqal(6) = "-RSQAL-BEDSILT"
   crsqal(7) = "-RSQAL-BEDCLAY"
   crsqal(8) = "-RSQAL-BEDTOT"
   crsqal(9) = "-RSQAL-TOTSAND"
   crsqal(10) = "-RSQAL-TOTSILT"
   crsqal(11) = "-RSQAL-TOTCLAY"
   crsqal(12) = "-RSQAL-TOTTOT"
   cgqif2(1) = "-ISQAL-SAND"
   cgqif2(2) = "-ISQAL-SILT"
   cgqif2(3) = "-ISQAL-CLAY"
   cgqif2(4) = "-ISQAL-TOT"
   cgqcf2(1) = "-DDQAL-HYDROL"
   cgqcf2(2) = "-DDQAL-OXID"
   cgqcf2(3) = "-DDQAL-PHOTOL"
   cgqcf2(4) = "-DDQAL-VOLAT"
   cgqcf2(5) = "-DDQAL-BIODEG"
   cgqcf2(6) = "-DDQAL-GEN"
   cgqcf2(7) = "-DDQAL-TOT"
   cgqcf6(1) = "-SQDEC-SUSPSAND"
   cgqcf6(2) = "-SQDEC-SUSPSILT"
   cgqcf6(3) = "-SQDEC-SUSPCLAY"
   cgqcf6(4) = "-SQDEC-BEDSAND"
   cgqcf6(5) = "-SQDEC-BEDSILT"
   cgqcf6(6) = "-SQDEC-BEDCLAY"
   cgqcf6(7) = "-SQDEC-BEDTOT"
   cgqcf7(1) = "-ADQAL-SUSPSAND"
   cgqcf7(2) = "-ADQAL-SUSPSILT"
   cgqcf7(3) = "-ADQAL-SUSPCLAY"
   cgqcf7(4) = "-ADQAL-BEDSAND"
   cgqcf7(5) = "-ADQAL-BEDSILT"
   cgqcf7(6) = "-ADQAL-BEDCLAY"
   cgqcf7(7) = "-ADQAL-TOT"
   cgqcf4(1) = "-DSQAL-SAND"
   cgqcf4(2) = "-DSQAL-SILT"
   cgqcf4(3) = "-DSQAL-CLAY"
   cgqcf4(4) = "-DSQAL-TOT"
   cgqcf5(1) = "-ROSQAL-SAND"
   cgqcf5(2) = "-ROSQAL-SILT"
   cgqcf5(3) = "-ROSQAL-CLAY"
   cgqcf5(4) = "-ROSQAL-TOT"
   cgqcf9(1) = "-OSQAL-SAND-"
   cgqcf9(2) = "-OSQAL-SILT-"
   cgqcf9(3) = "-OSQAL-CLAY-"
   cgqcf9(4) = "-OSQAL-TOT-"

   !     Zero variables which may be used in balances and totals
   padtot = 0.0
   pgqif1 = 0.0
   pgqif2(1) = 0.0
   pgqif2(2) = 0.0
   pgqif2(3) = 0.0
   pgqif2(4) = 0.0
   pgqcf1 = 0.0
   pgqcf2(7) = 0.0
   pgqcf6(7) = 0.0
   pgqcf3 = 0.0
   pgqcf5(4) = 0.0
   pgqcf3 = 0.0
   prsqal(12) = 0.0

   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** GQUAL ***")
   END IF

   DO i = 1, NGqual
      WRITE(gqname, 99003)(GQid(j, i), j = 1, 5)
      99003 FORMAT(5A4)
      gqname = adjustl(gqname)

      !       convert variables to external units

      facta = CInv(i)

      !       rchres-wide variables

      pgqif1 = GQif1(i, Lev) * facta

      IF (QAlfg(7, i) == 1) THEN

         CALL trnvec(i4, GQif2(1, i, Lev), facta, rzero, pgqif2(1))

      ELSE
         DO j = 1, 4
            pgqif2(j) = 0.0
         END DO
      END IF

      !       storages

      prdqal = RDqal(i) * facta

      IF (QAlfg(7, i) == 1) THEN

         CALL trnvec(i12, RSqal(1, i), facta, rzero, prsqal(1))

      ELSE
         DO j = 1, 12
            prsqal(j) = 0.0
         END DO
      END IF

      pgqst = REAL(GQst(i, 1) * facta, KIND=KIND(pgqst))
      pgqsts = REAL(GQst(i, Lev) * facta, KIND=KIND(pgqsts))

      !       computed fluxes

      IF (DAugfg(i) == 1) THEN
         pgqcf1 = GQcf1(i, Lev) * facta
      ELSE
         pgqcf1 = 0.0
      END IF

      IF (QAlgfg(i) == 1) THEN

         CALL trnvec(i7, GQcf2(1, i, Lev), facta, rzero, pgqcf2(1))

      ELSE
         DO j = 1, 7
            pgqcf2(j) = 0.0
         END DO
      END IF

      pgqcf3 = GQcf3(i, Lev) * facta

      IF (QAlfg(7, i) == 1) THEN

         CALL trnvec(i4, GQcf4(1, i, Lev), facta, rzero, pgqcf4(1))

         CALL trnvec(i4, GQcf5(1, i, Lev), facta, rzero, pgqcf5(1))

         CALL trnvec(i7, GQcf6(1, i, Lev), facta, rzero, pgqcf6(1))

         CALL trnvec(i7, GQcf7(1, i, Lev), facta, rzero, pgqcf7(1))

      ELSE
         DO j = 1, 4
            pgqcf4(j) = 0.0
            pgqcf5(j) = 0.0
         END DO
         DO j = 1, 7
            pgqcf6(j) = 0.0
            pgqcf7(j) = 0.0
         END DO
      END IF

      IF (NExits > 1) THEN

         !         exit-specific variables

         CALL trnvec(NExits, GQcf8(1, i, Lev), facta, rzero, pgqcf8(1))

         IF (QAlfg(7, i) == 1) THEN
            !           qual is sediment associated
            DO j = 1, 3
               CALL trnvec(NExits, GQcf9(1, j, i, Lev), facta, rzero, pgqcf9(1, j))
            END DO
            DO n = 1, NExits
               pgqcf9(n, 4) = pgqcf9(n, 1) + pgqcf9(n, 2) + pgqcf9(n, 3)
            END DO
         ELSE
            !           zero sediment fluxes
            DO j = 1, 5
               DO k = 1, 4
                  pgqcf9(j, k) = 0.0
               END DO
            END DO
         END IF
      END IF

      !       do printout on printu

      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99002)(GQid(j, i), j = 1, 5)
         99002 FORMAT(/, "   GENERALIZED QUALITY", 20X, 5A4)
         WRITE(Printu, 99004) i
         99004 FORMAT(" ", "  CONSTITUENT NO.", i3)
         WRITE(Printu, 99005)
         99005 FORMAT(/, "   STATE VARIABLES")
         WRITE(Printu, 99006) COncid(i), DQal(i)
         99006 FORMAT(" ", "    DISSOLVED CONCENTRATION", 2X, "(", a4, "/L)", 3X, 1PE10.3)

         IF (QAlfg(7, i) == 1) THEN
            WRITE(Printu, 99007)
            99007 FORMAT(/, "     CONCENTRATION ASSOCIATED", 12X, "SUSP. SAND  ", &
                  &"SUSP. SILT  SUSP. CLAY    BED SAND    BED SILT    ", "BED CLAY")
            WRITE(Printu, 99008) COncid(i), (SQal(j, i), j = 1, 6)
            99008 FORMAT("     WITH SEDIMENT", 2X, "(", a4, "/MG)", 12X, 1PE10.3, 2X, 1PE10.3, 2X, &
                  & 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3)
         END IF

         WRITE(Printu, 99009)(QTyid(j, i), j = 1, 2), prdqal
         99009 FORMAT(/, "     DISSOLVED STORAGE", 2X, "(", 2A4, ")", 7X, 1PE10.3)

         IF (QAlfg(7, i) == 1) THEN
            WRITE(Printu, 99010)(QTyid(j, i), j = 1, 2)
            99010 FORMAT(/, "     STORAGE ON SEDIMENT", 2X, "(", 2A4, ")", 8X, "ON SAND", &
                  &"     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99011) prsqal
            99011 FORMAT(" ", 6X, "SUSPENDED", 25X, 3(1PE10.3, 2X), 1PE10.3/" ", 6X, "BED", 31X, &
                  & 3(1PE10.3, 2X), 1PE10.3/" ", 6X, "TOTAL", 29X, 3(1PE10.3, 2X), 1PE10.3)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = DQal(i)
         chead(acnt) = trim(gqname) // "-DQAL"
         clen(acnt) = len_trim(chead(acnt))
         IF (QAlfg(7, i) == 1) THEN
            DO j = 1, 6
               acnt = acnt + 1
               aprint(acnt) = SQal(j, i)
               chead(acnt) = trim(gqname) // csqal(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         acnt = acnt + 1
         aprint(acnt) = prdqal
         chead(acnt) = trim(gqname) // "-RDQAL"
         clen(acnt) = len_trim(chead(acnt))
         IF (QAlfg(7, i) == 1) THEN
            DO j = 1, 12
               acnt = acnt + 1
               aprint(acnt) = prsqal(j)
               chead(acnt) = trim(gqname) // crsqal(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total storage of qual in rchres

      totsto = prdqal + prsqal(12)
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99012)(QTyid(j, i), j = 1, 2), totsto
         99012 FORMAT(/, "     TOTAL STORAGE", 2X, "(", 2A4, ")", 11X, 1PE10.3)

         !         calculate and print input fluxes of qual
         WRITE(Printu, 99013)(QTyid(j, i), j = 1, 2)
         99013 FORMAT(/, "   FLUXES", 2X, "(", 2A4, ")")
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totsto
         chead(acnt) = trim(gqname) // "-RRQAL"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      padfg = 0
      !brb    initialize atmospheric deposition inflows for a qual
      pgcf10 = 0.0
      pgcf11 = 0.0
      padtot = 0.0
      j = (i - 1) * 2 + 1
      IF ((GQadfg(j)/=0) .OR. (GQadfg(j + 1)/=0)) padfg = 1

      IF (padfg == 0) THEN
         IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
            WRITE(Printu, 99014) pgqif1
            99014 FORMAT("     INFLOW OF DISSOLVED QUAL", 12X, 1PE10.3)
         END IF
         IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pgqif1
            chead(acnt) = trim(gqname) // "-IDQAL"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      ELSE
         IF (GQadfg(j)/=0) THEN
            pgcf10 = GQcf10(i, Lev) * facta
         ELSE
            pgcf10 = 0.0
         END IF
         IF (GQadfg(j + 1)/=0) THEN
            pgcf11 = GQcf11(i, Lev) * facta
         ELSE
            pgcf11 = 0.0
         END IF
         padtot = pgcf10 + pgcf11

         IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
            WRITE(Printu, 99015)
            99015 FORMAT("     INFLOW OF DISSOLVED QUAL", 2X, "<---ATMOSPHERIC", &
                  &" DEPOSITION--->     OTHER")
            WRITE(Printu, 99016)
            99016 FORMAT(" ", 37X, "DRY       WET     TOTAL    INFLOW")
            WRITE(Printu, 99017)
            99017 FORMAT(" ", 30X, "    GQADDR    GQADWT   ATM DEP     IDQAL")
            WRITE(Printu, 99018) pgcf10, pgcf11, padtot, pgqif1
            99018 FORMAT(" ", 30X, 4(1PE10.3))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pgcf10
            chead(acnt) = trim(gqname) // "-GQADDR"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pgcf11
            chead(acnt) = trim(gqname) // "-GQADWT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot
            chead(acnt) = trim(gqname) // "-GQADEP"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pgqif1
            chead(acnt) = trim(gqname) // "-IDQAL"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF

      IF (QAlfg(7, i) == 1) THEN
         IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
            WRITE(Printu, 99019)
            99019 FORMAT(/, "     INFLOW OF QUAL ON SEDIMENT", 10X, "   ON SAND", &
                  &"     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99020) pgqif2
            99020 FORMAT(" ", 38X, 4(2X, 1PE10.3))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
            DO j = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pgqif2(j)
               chead(acnt) = trim(gqname) // cgqif2(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total inflow of qual

      totin = pgqif1 + pgqif2(4) + padtot
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99021) totin
         99021 FORMAT(/, "     TOTAL INFLOW", 24X, 1PE10.3)

         IF (DAugfg(i) == 1) THEN
            WRITE(Printu, 99022) pgqcf1
            99022 FORMAT(/, "     INPUT FROM DECAY OF PARENT COMPOUNDS", 1PE10.3)
         END IF

         IF (QAlgfg(i) == 1) THEN
            WRITE(Printu, 99023)
            99023 FORMAT(/, "     DECAY OF DISSOLVED QUAL", 13X, "HYDROLYSIS   ", &
                  &"OXIDATION  PHOTOLYSIS  VOLATILIZ.   BIODEGRD.  ", "GEN. DECAY       TOTAL")
            WRITE(Printu, 99024) pgqcf2
            99024 FORMAT(" ", 40X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X,&
                  & 1PE10.3, 2X, 1PE10.3)
         END IF

         IF (QAlfg(7, i) == 1) THEN
            WRITE(Printu, 99025)
            99025 FORMAT(/, "     DECAY OF QUAL ON SEDIMENT", 11X, "SUSP. SAND  ", &
                  &"SUSP. SILT  SUSP. CLAY    BED SAND    BED SILT    ", "BED CLAY       TOTAL")
            WRITE(Printu, 99026) pgqcf6
            99026 FORMAT(" ", 40X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X,&
                  & 1PE10.3, 2X, 1PE10.3)
            WRITE(Printu, 99027)
            99027 FORMAT(/, "     ADSORPTION/DESORPTION", 15X, "SUSP. SAND  ", &
                  &"SUSP. SILT  SUSP. CLAY    BED SAND    BED SILT    ", "BED CLAY       TOTAL")
            WRITE(Printu, 99028) pgqcf7
            99028 FORMAT(" ", 6X, "(POSITIVE INDICATES ADSORPTION)", 3X, 1PE10.3, 2X, 1PE10.3, 2X, &
                  & 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3)
            WRITE(Printu, 99029)
            99029 FORMAT(/, "     DEPOSITION/SCOUR", 20X, "   ON SAND     ", &
                  &"ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99030) pgqcf4
            99030 FORMAT(" ", 6X, "(POSITIVE INDICATES DEPOSITION)", 3X, 1PE10.3, 2X, 1PE10.3, 2X, &
                  & 1PE10.3, 2X, 1PE10.3)
         END IF

         WRITE(Printu, 99031) pgqcf3
         99031 FORMAT(/, "     TOTAL OUTFLOW OF DISSOLVED QUAL", 5X, 1PE10.3)

         IF (QAlfg(7, i) == 1) THEN
            WRITE(Printu, 99032)
            99032 FORMAT(/, "     TOTAL OUTFLOW OF QUAL ON SEDIMENT", 3X, &
                  &"   ON SAND     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99033) pgqcf5
            99033 FORMAT(" ", 40X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totin
         chead(acnt) = trim(gqname) // "-TIQAL"
         clen(acnt) = len_trim(chead(acnt))
         IF (DAugfg(i) == 1) THEN
            acnt = acnt + 1
            aprint(acnt) = pgqcf1
            chead(acnt) = trim(gqname) // "-PDQAL"
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (QAlgfg(i) == 1) THEN
            DO j = 1, 7
               acnt = acnt + 1
               aprint(acnt) = pgqcf2(j)
               chead(acnt) = trim(gqname) // cgqcf2(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         IF (QAlfg(7, i) == 1) THEN
            DO j = 1, 7
               acnt = acnt + 1
               aprint(acnt) = pgqcf6(j)
               chead(acnt) = trim(gqname) // cgqcf6(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            DO j = 1, 7
               acnt = acnt + 1
               aprint(acnt) = pgqcf7(j)
               chead(acnt) = trim(gqname) // cgqcf7(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            DO j = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pgqcf4(j)
               chead(acnt) = trim(gqname) // cgqcf4(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         acnt = acnt + 1
         aprint(acnt) = pgqcf3
         chead(acnt) = trim(gqname) // "-RODQAL"
         clen(acnt) = len_trim(chead(acnt))
         IF (QAlfg(7, i) == 1) THEN
            DO j = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pgqcf5(j)
               chead(acnt) = trim(gqname) // cgqcf5(j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total outflow of qual

      totout = pgqcf3 + pgqcf5(4)
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99034) totout
         99034 FORMAT(/, "     TOTAL OUTFLOW", 23X, 1PE10.3)

         IF (NExits > 1) THEN
            WRITE(Printu, 99035)
            99035 FORMAT(/, "     DISSOLVED OUTFLOW FOR EACH EXIT")
            DO n = 1, NExits
               WRITE(Printu, 99036) n, pgqcf8(n)
               99036 FORMAT(" ", 6X, "EXIT", i3, 27X, 1PE10.3)
            END DO

            IF (QAlfg(7, i) == 1) THEN
               WRITE(Printu, 99037)
               99037 FORMAT(/, "     OUTFLOW ON SEDIMENT FOR EACH EXIT", 3X, &
                     &"   ON SAND     ON SILT     ON CLAY       TOTAL")
               DO n = 1, NExits
                  WRITE(Printu, 99038) n, (pgqcf9(n, k), k = 1, 4)
                  99038 FORMAT(" ", 6X, "EXIT", i3, 25X, 4(2X, 1PE10.3))
               END DO
            END IF
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totout
         chead(acnt) = trim(gqname) // "-TROQAL"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO n = 1, NExits
               CALL intchr(n, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pgqcf8(n)
               chead(acnt) = trim(gqname) // "-ODQAL-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
               DO j = 1, 4
                  acnt = acnt + 1
                  aprint(acnt) = pgqcf9(n, j)
                  chead(acnt) = trim(gqname) // cgqcf9(j)
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END DO
         END IF
      END IF

      !       material balance check

      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(unitid, 99039)(QTyid(j, i), j = 1, 2)
         99039 FORMAT(2A4)
      END IF

      !       calculate quantity of material entering rchres

      gqin = padtot + pgqif1 + pgqif2(4) + pgqcf1

      !       calculate net gain or loss of material to the rchres

      gqdif = gqin - pgqcf2(7) - pgqcf6(7) - pgqcf3 - pgqcf5(4)

      CALL balchk(i3, RChno, DAtim, MEssu, Printu, MSgfl, pgqsts, pgqst, gqin, gqdif, unitid, i1, &
            & GQwcnt(i))
   END DO

   IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(6) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'GQUAL   ',
         !    1          (CLEN(J),(CHEAD(J)(K:K),K=1,CLEN(J)),J=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "GQUAL   ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(6) = -BFlag(6)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'GQUAL   ',UNITFG,
      !    1         LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "GQUAL   ", Unitfg, Lev, exdat, acnt, aprint)
   END IF

END SUBROUTINE gqprt


!     4.2(3).9.5

SUBROUTINE gqrb
   USE hspf_scratch_crhgq, ONLY: &
         adfp, &
         adqal, &
         cinv, &
         ddfp, &
         ddqal, &
         dsfp, &
         dsqal, &
         gqaddr, &
         gqaddx, &
         gqadep, &
         gqadpx, &
         gqadwt, &
         gqadwx, &
         idqal, &
         isqal, &
         ivl1, &
         nexits, &
         ngqual, &
         odfp, &
         odqal, &
         osfp, &
         osqal, &
         pdfp, &
         pdqal, &
         qalfg, &
         rcdqfp, &
         rcsqfp, &
         rodfp, &
         rodqal, &
         rosfp, &
         rosqal, &
         sqdec, &
         sqdfp, &
         tiqal, &
         tiqalx, &
         tosfp, &
         tosqal, &
         troqal, &
         troqfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section gqual

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cc
   INTEGER :: i, k, l, n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO l = 1, NGqual

      cc = CInv(l)
      IF (PDfp(l) >= 1) PAd(PDfp(l) + IVl1) = PDqal(l) * cc
      IF (GQaddx(l) >= 1) PAd(GQaddx(l) + IVl1) = GQaddr(l) * cc
      IF (GQadwx(l) >= 1) PAd(GQadwx(l) + IVl1) = GQadwt(l) * cc
      IF (GQadpx(l) >= 1) PAd(GQadpx(l) + IVl1) = GQadep(l) * cc
      DO i = 1, 7
         IF (DDfp(i, l) >= 1) PAd(DDfp(i, l) + IVl1) = DDqal(i, l) * cc
      END DO
      IF (ROdfp(l) >= 1) PAd(ROdfp(l) + IVl1) = ROdqal(l) * cc
      IF (TRoqfp(l) >= 1) PAd(TRoqfp(l) + IVl1) = TRoqal(l) * cc
      IF (RCdqfp(l) >= 1) PAd(RCdqfp(l) + IVl1) = IDqal(l) * cc
      IF (TIqalx(l) >= 1) PAd(TIqalx(l) + IVl1) = TIqal(l) * cc

      IF (QAlfg(7, l) == 1) THEN
         !         qual is associated with sediment, and additional time
         !         series can be output
         DO i = 1, 4
            IF (RCsqfp(i, l) >= 1) PAd(RCsqfp(i, l) + IVl1) = ISqal(i, l) * cc
            IF (DSfp(i, l) >= 1) PAd(DSfp(i, l) + IVl1) = DSqal(i, l) * cc
            IF (ROsfp(i, l) >= 1) PAd(ROsfp(i, l) + IVl1) = ROsqal(i, l) * cc
         END DO
         DO i = 1, 7
            IF (SQdfp(i, l) >= 1) PAd(SQdfp(i, l) + IVl1) = SQdec(i, l) * cc
            IF (ADfp(i, l) >= 1) PAd(ADfp(i, l) + IVl1) = ADqal(i, l) * cc
         END DO
      END IF

      IF (NExits > 1) THEN
         DO n = 1, NExits
            IF (ODfp(n, l) >= 1) PAd(ODfp(n, l) + IVl1) = ODqal(n, l) * cc
         END DO
         IF (QAlfg(7, l) == 1) THEN
            DO n = 1, NExits
               DO k = 1, 3
                  IF (OSfp(n, k, l) >= 1) PAd(OSfp(n, k, l) + IVl1) = OSqal(n, k, l) * cc
               END DO
               IF (TOsfp(n, l) >= 1) PAd(TOsfp(n, l) + IVl1) = TOsqal(n, l) * cc
            END DO
         END IF
      END IF

   END DO

END SUBROUTINE gqrb


!     4.2(3).8.5

SUBROUTINE gqrp
   USE hspf_scratch_crhgq, ONLY: &
         cinv, &
         dqal, &
         dqfp, &
         ivl1, &
         ngqual, &
         qalfg, &
         rdfp, &
         rdqal, &
         rrfp, &
         rrqal, &
         rsfp, &
         rsqal, &
         sqal, &
         sqfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section gqual

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cc
   INTEGER :: i, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO l = 1, NGqual
      cc = CInv(l)
      IF (DQfp(l) >= 1) PAd(DQfp(l) + IVl1) = DQal(l)
      IF (RDfp(l) >= 1) PAd(RDfp(l) + IVl1) = RDqal(l) * cc
      IF (RRfp(l) >= 1) PAd(RRfp(l) + IVl1) = RRqal(l) * cc

      IF (QAlfg(7, l) == 1) THEN
         !         qual is sediment associated, and the following time
         !         series may be output
         DO i = 1, 6
            IF (SQfp(i, l) >= 1) PAd(SQfp(i, l) + IVl1) = SQal(i, l)
         END DO
         DO i = 1, 12
            IF (RSfp(i, l) >= 1) PAd(RSfp(i, l) + IVl1) = RSqal(i, l) * cc
         END DO
      END IF

   END DO

END SUBROUTINE gqrp


!     4.2(3).10.3.5

SUBROUTINE gqrst(Lev)
   USE hspf_scratch_crhgq, ONLY: &
         gqcf1, &
         gqcf10, &
         gqcf11, &
         gqcf2, &
         gqcf3, &
         gqcf4, &
         gqcf5, &
         gqcf6, &
         gqcf7, &
         gqcf8, &
         gqcf9, &
         gqif1, &
         gqif2, &
         gqst, &
         nexits, &
         ngqual, &
         qalfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for module section gqual

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i3, i4, i7, l
   REAL :: rzero

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i4 = 4
   i7 = 7
   rzero = 0.0
   DO l = 1, NGqual
      !       handle flux groups dealing with rchres-wide variables

      CALL setvec(i1, rzero, GQif1(l, Lev))

      CALL setvec(i1, rzero, GQcf1(l, Lev))

      CALL setvec(i7, rzero, GQcf2(1, l, Lev))

      CALL setvec(i1, rzero, GQcf3(l, Lev))
      CALL setvec(i3, rzero, GQcf10(1, Lev))
      CALL setvec(i3, rzero, GQcf11(1, Lev))

      IF (QAlfg(7, l) == 1) THEN
         !         qual is sediment associated- zero some additional fluxes

         CALL setvec(i4, rzero, GQcf4(1, l, Lev))

         CALL setvec(i4, rzero, GQcf5(1, l, Lev))

         CALL setvec(i7, rzero, GQcf6(1, l, Lev))

         CALL setvec(i7, rzero, GQcf7(1, l, Lev))

         CALL setvec(i4, rzero, GQif2(1, l, Lev))

      END IF

      IF (NExits > 1) THEN
         !         handle fluxes associated with individual exits

         CALL setvec(NExits, rzero, GQcf8(1, l, Lev))

         IF (QAlfg(7, l) == 1) THEN
            DO i = 1, 3
               CALL setvec(NExits, rzero, GQcf9(1, i, l, Lev))
            END DO
         END IF
      END IF
      !       keep presend gqual storages in state variable array used for
      !       for material balance check

      GQst(l, Lev) = GQst(l, 1)
   END DO

END SUBROUTINE gqrst
