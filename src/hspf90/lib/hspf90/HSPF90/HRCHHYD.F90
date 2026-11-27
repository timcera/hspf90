SUBROUTINE phydr
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_crintp_v2
   USE hspf_category_state, ONLY: &
         ncat, &
         catnam
   USE hspf_scratch_crhhd, ONLY: &
         akappa, &
         aux1fg, &
         aux2fg, &
         aux3fg, &
         avdep, &
         avsect, &
         avvel, &
         categ, &
         cdfvol, &
         cevap, &
         cevapc, &
         cevapf, &
         cevapp, &
         cfvol, &
         cfvolc, &
         cfvolf, &
         cfvolp, &
         cgeom1, &
         cgeom2, &
         cgeom3, &
         cgeom4, &
         clenth, &
         cmann, &
         cnode1, &
         cnode2, &
         coff1, &
         coff2, &
         cogtc, &
         cogte, &
         cogtp, &
         coks, &
         colind, &
         convf, &
         convfm, &
         cotdgt, &
         cprec, &
         cprecc, &
         cprecf, &
         cq0, &
         cshape, &
         cvol, &
         datim, &
         day, &
         db50, &
         delth, &
         delts, &
         dep, &
         dts, &
         dwdeca, &
         dwhead, &
         dwunit, &
         dwwqfg, &
         dwwqnm, &
         dwwqun, &
         facta1, &
         gam, &
         grav, &
         hrad, &
         hydrfg, &
         hyecnt, &
         hypm1, &
         hywcnt, &
         irexit, &
         irminv, &
         ks, &
         len, &
         lkfg, &
         messu, &
         mon, &
         msgfl, &
         mxcat, &
         mxcusr, &
         mxexit, &
         ncats, &
         ncogt, &
         ncols, &
         ncond, &
         ndays, &
         ndinit, &
         ndmax, &
         ndsurc, &
         ndwqin, &
         nelev, &
         nexits, &
         nlocin, &
         nnode, &
         nodex, &
         nodfv, &
         nodgt, &
         norif, &
         nponda, &
         nrows, &
         nweir, &
         nxtmon, &
         ocd, &
         odfvfg, &
         odgtfg, &
         oflap, &
         ogeom1, &
         ogeom2, &
         ogeom3, &
         ogeom4, &
         onode1, &
         onode2, &
         ooff, &
         orat, &
         oshape, &
         otype, &
         outdgt, &
         rchno, &
         rchtab, &
         rirdem, &
         rirsht, &
         rirwdl, &
         ro, &
         rowpt, &
         sarea, &
         slope, &
         stage, &
         stcor, &
         tau, &
         twid, &
         ustar, &
         uunits, &
         vconfg, &
         vol, &
         vzerpt, &
         wcd, &
         wcd2, &
         wec, &
         wflap, &
         wgeom1, &
         wgeom2, &
         wgeom3, &
         wgeom4, &
         wnode1, &
         wnode2, &
         woff, &
         wshape, &
         wtype
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input to the hydr section of the rchres module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR1 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: bgrp, i1, i2, i20, i4

   !  + + + LOCAL VARIABLES + + +
   REAL :: afact, eqvol, pcvol, psarea, rtmp, sumfrc, vfact
   INTEGER, DIMENSION(MXCUSR) :: catpos, ival
   INTEGER, DIMENSION(MXCAT) :: cinit
   CHARACTER(4), DIMENSION(100) :: cnname1, cnname2, nname
   CHARACTER(4), DIMENSION(10) :: coname1, coname2, cwname1, cwname2
   CHARACTER(1), DIMENSION(12) :: cprio1
   CHARACTER(12) :: cprior
   CHARACTER(20), DIMENSION(100) :: csc
   CHARACTER(1), DIMENSION(4) :: ctag1
   CHARACTER(1), DIMENSION(20) :: ctag2
   CHARACTER(20) :: ctag20
   CHARACTER(4) :: ctag4
   CHARACTER(8) :: ctag8
   INTEGER :: dd, fg, ftabno, ftbdsn, i, ic, icat, ifound, ig, ix, j, levnd, levst, mm, n, nval, &
         & oecnt, retcod, rowadd, sclu, sgrp, tbno, tbsb, yy
   REAL(KIND=REAL64) :: dtmp
   REAL, DIMENSION(MXCUSR * 6) :: rval
   REAL, DIMENSION(100 * 9) :: rvald

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cprior, cprio1), (ctag1, ctag4), (ctag2, ctag20)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i2, i4, i20/1, 2, 4, 20/, bgrp/12/

   !  + + + EXTERNALS + + +
   EXTERNAL auxil, catsrt, disch, fndrow, ftable, ftbwdm, hsckfl, itable, omsg, omstc, omsti, &
         & omstr, rtable, shear, tagval, zipd, zipi, zipr

   !     + + + HISTORY + + +
   !     12/11/2003   JTL   corrected metric GAM from 1000. to 9806.

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      !       processing hydr message
      WRITE(MEssu, 99003)

      !     + + + OUTPUT FORMATS + + +
      99003 FORMAT(/, " PROCESSING INPUT FOR SECTION HYDR")
   END IF
   !     cluster containing error and warning message details
   sclu = 341

   !     warning message counter initialization
   i = 2
   n = 0
   CALL zipi(i, n, HYwcnt)

   !     error message counter initialization
   i = 6
   n = 0
   CALL zipi(i, n, HYecnt)

   !       there are categories in category block - place in osv
   IF (NCat >= 1) NCats = NCat

   !     process values in table-type HYDR-PARM1
   tbno = 5
   tbsb = 1
   nval = 19
   CALL itable(tbno, tbsb, nval, UUnits, HYpm1(1))

   !     check for consistency among "auxiliary flags"
   IF (((AUx2fg == 1) .AND. (AUx1fg == 0)) .OR. ((AUx3fg == 1) .AND. (AUx2fg == 0))) THEN
      sgrp = 10
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     compute consequential data
   NOdfv = 0
   NOdgt = 0
   DO ix = 1, NExits
      !         outflow a function of volume
      IF (ODfvfg(ix)/=0) NOdfv = NOdfv + 1

      !         outflow a function of time
      IF (ODgtfg(ix)/=0) NOdgt = NOdgt + 1
   END DO

   !     process values in table-type HYDR-PARM2
   !     two of the values (FTBDSN and FTABNO) are actually integer,
   !     but are read as real values with the other real values
   tbno = 6
   tbsb = 1
   nval = 7
   CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
   ftbdsn = INT(rval(1), KIND=KIND(ftbdsn))
   ftabno = INT(rval(2), KIND=KIND(ftabno))
   LEn = rval(3)
   DElth = rval(4)
   STcor = rval(5)
   KS = rval(6)
   DB50 = rval(7)
   SLope = DElth / LEn
   !     von karmen constant
   AKappa = 0.4

   !     factors for conversion between external & internal units and
   !     constants whose values depend on unit system
   IF (UUnits == 1) THEN
      !       english system
      !       acres to ft2
      afact = 43560.0
      !       acre-ft to ft3
      vfact = afact
      !       unit weight of water
      GAm = 62.4
      !       gravitational acceleration
      GRav = 32.2
   ELSE
      !       metric system
      !       ha to m2
      afact = 10000.0
      !       mm3 to m3
      vfact = 1.0E06
      !       unit weight of water
      !JTL    corrected metric GAM 12/11/2003 from 1000.
      !        GAM=1000.
      GAm = 9806.0
      !       gravitational acceleration
      GRav = 9.81
   END IF

   !     process the ftable
   IF (ftbdsn == 0) THEN
      !       ftable from uci
      CALL ftable(ftabno, afact, vfact, NRows, NCols, RChtab, VZerpt, retcod)
   ELSE
      !       ftable from wdm file
      CALL ftbwdm(ftabno, ftbdsn, afact, vfact, UUnits, NRows, NCols, RChtab, VZerpt, retcod)
   END IF

   !     initialize other variables not controlled by user
   ROwpt = VZerpt

   !     compute other consequential information
   COks = 1.0 - KS
   FActa1 = 1.0 / (COks * DElts)

   IF (VConfg == 1) THEN
      !       f(vol) adjustment factors vary through the year
      !       get values from table-type MON-CONVF
      tbno = 7
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, COnvfm(1))
      !       value for first day of run
      COnvf = dayval(COnvfm(MOn), COnvfm(NXtmon), DAy, NDays)
   ELSE
      COnvf = 1.0
   END IF

   !     process values in table-type HYDR-IRRIG
   tbno = 8
   tbsb = 1
   nval = 2
   CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
   IRexit = INT(rval(1), KIND=KIND(IRexit))
   IRminv = rval(2)

   IF (IRexit >= 1) THEN
      !       check that no demand flags are set
      IF ((ODfvfg(IRexit)/=0) .OR. (ODgtfg(IRexit)/=0)) THEN
         !         error - invalid demand flag
         CALL omsti(IRexit)
         sgrp = 30
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   !     initialize irrigation variables
   RIrwdl = 0.0
   RIrdem = 0.0
   RIrsht = 0.0

   !     process values in table-type HYDR-INIT
   tbno = 9
   tbsb = 1
   nval = 12
   CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
   VOl = rval(1)

   IF (NCats <= 0) THEN
      !       no categories active
      icat = 0
   ELSE
      !       parse category for initial storage
      WRITE(ctag4, 99004) rval(2)
      i = 1
      oecnt = ECount
      CALL tagval(ctag4(3:4), i, MEssu, MSgfl, sclu, bgrp, ECount, icat)
      IF (oecnt > ECount) THEN
         !         error - tag was unrecognized
         sgrp = 31
         CALL omstc(i2, ctag1(3))
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF
   DO ix = 1, NExits
      COlind(ix) = rval(ix + 2)
      IF (NCats <= 0) THEN
         !         no categories
         OUtdgt(ix) = rval(ix + 7)
      ELSE
         !         zero outdgt for adding category demands later
         OUtdgt(ix) = 0.0
      END IF
   END DO

   !     initialize category variables
   dtmp = 0.0
   CALL zipd(MXCAT, dtmp, CVol)
   n = MXCAT * MXEXIT
   rtmp = 0.0
   CALL zipr(n, rtmp, CDfvol)
   CALL zipr(n, rtmp, COtdgt)

   !     category processing

   IF (NCats >= 1) THEN
      !       read category-specific tables

      !       process values in table-type HYDR-CATEGORY
      tbno = 10
      tbsb = 1
      nval = 8
      CALL itable(tbno, tbsb, nval, UUnits, ival)
      DO i = 1, nval - 1
         WRITE(ctag4, 99004) ival(i)
         oecnt = ECount
         CALL tagval(ctag4(3:4), i1, MEssu, MSgfl, sclu, bgrp, ECount, CAteg(i))
         IF (oecnt > ECount) THEN
            !           error - tag was unrecognized
            sgrp = 32
            CALL omstc(i2, ctag1(3))
            CALL omsti(i)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END DO
      NCogt = ival(8)

      !       distribute initial volume

      IF (icat > 0) THEN
         !         user specified a category for all initial storage
         CVol(icat) = VOl
      ELSE IF (icat < 0) THEN
         !         process values in table-type HYDR-CINIT
         tbno = 11
         tbsb = 1
         nval = -icat * 2
         CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
         sumfrc = 0.0
         DO i = 1, -icat
            WRITE(ctag4, 99004) rval(i * 2 - 1)
            oecnt = ECount
            CALL tagval(ctag4(3:4), i1, MEssu, MSgfl, sclu, bgrp, ECount, cinit(i))
            IF (oecnt > ECount) THEN
               !             error - tag was unrecognized
               sgrp = 33
               CALL omstc(i2, ctag1(3))
               CALL omsti(i)
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            sumfrc = sumfrc + rval(i * 2)
            CVol(cinit(i)) = VOl * rval(i * 2)
         END DO
         IF (sumfrc <= 0.0) THEN
            !           divide equally among all listed categories
            eqvol = REAL(-VOl / (float(icat)), KIND=KIND(eqvol))
            DO i = 1, -icat
               CVol(ic) = eqvol
            END DO
         ELSE IF (abs(sumfrc - 1.0) > 1.0E-5) THEN
            !           error - fractions do not sum to one or zero
            sgrp = 34
            CALL omstr(sumfrc)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      ELSE
         !         assume equal volumes
         eqvol = REAL(VOl / (float(NCats)), KIND=KIND(eqvol))
         DO ic = 1, NCats
            CVol(ic) = eqvol
         END DO
      END IF

      IF (CPrec < 0) THEN
         !         process values in table-type HYDR-CPREC
         tbno = 12
         tbsb = 1
         nval = -CPrec * 2
         CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
         sumfrc = 0.0
         DO i = 1, -CPrec
            WRITE(ctag4, 99004) rval(i * 2 - 1)
            oecnt = ECount
            CALL tagval(ctag4(3:4), i1, MEssu, MSgfl, sclu, bgrp, ECount, CPrecc(i))
            IF (oecnt > ECount) THEN
               !             error - tag was unrecognized
               sgrp = 35
               CALL omstc(i2, ctag1(3))
               CALL omsti(i)
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            CPrecf(i) = rval(i * 2)
            sumfrc = sumfrc + rval(i * 2)
         END DO
         IF ((sumfrc > 0.0) .AND. (abs(sumfrc - 1.0) > 1.0E-5)) THEN
            !           error - fractions do not sum to one or zero
            sgrp = 36
            CALL omstr(sumfrc)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END IF

      IF (CEvap < 0) THEN
         !         process values in table-type HYDR-CEVAP
         tbno = 13
         tbsb = 1
         nval = -CEvap * 3
         CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
         DO i = 1, -CEvap
            WRITE(ctag4, 99004) rval(i * 3 - 2)
            oecnt = ECount
            CALL tagval(ctag4(3:4), i1, MEssu, MSgfl, sclu, bgrp, ECount, CEvapc(i))
            IF (oecnt > ECount) THEN
               !             error - tag was unrecognized
               sgrp = 37
               CALL omstc(i2, ctag1(3))
               CALL omsti(i)
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            CEvapp(i) = INT(rval(i * 3 - 1), KIND=KIND(CEvapp(i)))
            CEvapf(i) = rval(i * 3)
         END DO

         !         sort by priority
         n = -CEvap
         i = 1
         CALL catsrt(n, i, CEvapc, CEvapp, CEvapf, catpos)

         !         check for fractions summing to unity or zero

         !         begin do-until loop on levels
         levnd = 0
         !           look for end of priority level
         20 sumfrc = 0.0
         i = levnd
         levst = levnd + 1
         Loop_1_1: DO
            i = i + 1
            sumfrc = sumfrc + CEvapf(i)
            IF (i >= n) THEN
               !               end of all levels
               levnd = i
               !               check if next is same level
            ELSE IF (CEvapp(i + 1)/=CEvapp(i)) THEN
               !                 next is not same level
               levnd = i
            END IF
            IF (levst <= levnd) THEN

               IF ((sumfrc > 0.0) .AND. (abs(sumfrc - 1.0) > 1.0E-5)) THEN
                  !             error - fractions do not sum to one or zero
                  sgrp = 38
                  CALL omstr(sumfrc)
                  CALL omsti(CEvapp(levnd))
                  CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
               END IF

               !         end of loop on levels
               IF (levnd >= n) EXIT Loop_1_1
               GOTO 20
            END IF
         END DO Loop_1_1
      END IF

      n = 0
      DO ix = 1, NExits
         !           this exit uses hydr-cfvol
         IF (CFvol(ix) < 0) n = n - CFvol(ix)
      END DO
      IF (n > 0) THEN
         !         process values in table-type HYDR-CFVOL
         tbno = 14
         tbsb = 1
         nval = n * 4
         CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
         DO i = 1, n
            ix = INT(rval(i * 4 - 2), KIND=KIND(ix))
            WRITE(ctag4, 99004) rval(i * 4 - 3)
            oecnt = ECount
            CALL tagval(ctag4(3:4), i1, MEssu, MSgfl, sclu, bgrp, ECount, CFvolc(i, ix))
            IF (oecnt > ECount) THEN
               !             error - tag was unrecognized
               sgrp = 39
               CALL omstc(i2, ctag1(3))
               CALL omsti(i)
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            CFvolp(i, ix) = ifix(rval(i * 4 - 1) + 0.1)
            CFvolf(i, ix) = rval(i * 4)
         END DO

         !         sort by priority
         DO ix = 1, NExits
            n = -CFvol(ix)
            IF (n > 0) THEN
               !             this exit has specified fvol categories
               i = 1
               CALL catsrt(n, i, CFvolc(1, ix), CFvolp(1, ix), CFvolf(1, ix), catpos)

               !             check for fractions summing to unity or zero

               !             begin do-until loop on levels
               levnd = 0
               !               look for end of priority level
               25 sumfrc = 0.0
               i = levnd
               levst = levnd + 1
               Loop_2_2: DO
                  i = i + 1
                  sumfrc = sumfrc + CFvolf(i, ix)
                  IF (i >= n) THEN
                     !                   end of all levels
                     levnd = i
                     !                   check if next is same level
                  ELSE IF (CFvolp(i + 1, ix)/=CFvolp(i, ix)) THEN
                     !                     next is not same level
                     levnd = i
                  END IF
                  IF (levst <= levnd) THEN

                     IF ((sumfrc > 0.0) .AND. (abs(sumfrc - 1.0) > 1.0E-5)) THEN
                        !                 error - fractions do not sum to one or zero
                        sgrp = 40
                        CALL omstr(sumfrc)
                        CALL omsti(CFvolp(levnd, ix))
                        CALL omsti(ix)
                        CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
                     END IF

                     !             end of loop on levels
                     IF (levnd >= n) EXIT Loop_2_2
                     GOTO 25
                  END IF
               END DO Loop_2_2
            END IF
         END DO
      END IF

      IF (NCogt > 0) THEN
         !         process values in table-type HYDR-CDEMAND
         tbno = 15
         tbsb = 1
         nval = NCogt * 6
         CALL rtable(tbno, tbsb, nval, UUnits, rval(1))
         DO ig = 1, NCogt
            WRITE(ctag4, 99004) rval(ig * 6 - 5)
            oecnt = ECount
            CALL tagval(ctag4(3:4), i1, MEssu, MSgfl, sclu, bgrp, ECount, COgtc(ig))
            IF (oecnt > ECount) THEN
               !             error - tag was unrecognized
               sgrp = 41
               CALL omstc(i2, ctag1(3))
               CALL omsti(i)
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            COgte(ig) = ifix(rval(ig * 6 - 4) + 0.1)
            WRITE(cprior, 99012) rval(ig * 6 - 3), rval(ig * 6 - 2), rval(ig * 6 - 1)
            !           try reading priority as a real number
            READ(cprior, 99001, ERR=30) COgtp(ig)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(f12.0)
            GOTO 60
            !             priority not a single number - try reading as date
            30 READ(cprior, 99002, ERR=40) yy, mm, dd
            99002 FORMAT(1X, i4, 2(1X, i2), 1X)
            GOTO 50
            !             error - priority not read correctly
            40 i = 12
            CALL omstc(i, cprio1)
            sgrp = 11
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            !             convert priority date to real number
            50 IF (yy > 0) THEN
               !               a year was given
               !                 month defaults to january
               IF (mm <= 0) mm = 1
               !                  day defaults to the first
               IF (dd <= 0) dd = 1
            END IF
            COgtp(ig) = float(yy) + (float(mm)) / 100.0 + (float(dd)) / 10000.0
            60 fg = abs(ODgtfg(COgte(ig)))
            COtdgt(fg, COgtc(ig)) = rval(ig * 6)
            OUtdgt(fg) = OUtdgt(fg) + COtdgt(fg, COgtc(ig))
         END DO

         !         sort by exit, then by priority
         i = 2
         CALL catsrt(NCogt, i, COgtc, COgte, COgtp, catpos)
      END IF
      !     end of category parameters
   END IF

   !     new section for dynamic wave routing

   !     variables to pass in (need to be added to the osv):
   !     DTS           -- integer, dynamic wave time step

   !     note: assume last one in list is the outfall, type is free
   !     NNODE         -- integer, number of nodes
   !     NODEX(NNODE)  -- real, node name
   !     NELEV(NNODE)  -- real, invert elevation
   !     NDMAX(NNODE)  -- real, max depth for this node
   !     NDINIT(NNODE) -- real, initial node depth
   !     NDSURC(NNODE) -- real, surcharge depth for this node
   !     NPONDA(NNODE) -- real, ponded area for this node
   !     NLOCIN(NNODE) -- real, local inflow timeseries subscript
   !     NDWQIN(NNODE) -- real, local wq inflow timeseries subscript

   !     NCOND         -- integer, number of conduits
   !     CNODE1(NCOND) -- integer, upstream conduit node index
   !     CNODE2(NCOND) -- integer, downstream conduit node index
   !     CLENTH(NCOND) -- real, conduit length
   !     CMANN(NCOND)  -- real, conduit mannings n
   !     COFF1(NCOND)  -- real, inlet offset
   !     COFF2(NCOND)  -- real, outlet offset
   !     CQ0(NCOND)    -- real, initial flow
   !     CSHAPE(NCOND) -- integer, conduit shape type
   !     CGEOM1(NCOND) -- real, first item of shape geometry
   !     CGEOM2(NCOND) -- real, second item of shape geometry
   !     CGEOM3(NCOND) -- real, third item of shape geometry
   !     CGEOM4(NCOND) -- real, fourth item of shape geometry

   !     NWEIR         -- integer, number of weirs
   !     WNODE1(NWEIR) -- integer, upstream node index
   !     WNODE2(NWEIR) -- integer, downstream node index
   !     WTYPE(NWEIR)  -- integer, weir shape type
   !     WOFF(NWEIR)   -- real, weir offset
   !     WCD(NWEIR)    -- real, weir dicharge coefficient
   !     WFLAP(NWEIR)  -- integer, flap gate present: yes1 or no0
   !     WEC(NWEIR)    -- integer, number of end contractions for tranv or trapez weir
   !     WCD2(NWEIR)   -- real, discharge coeff for triangular ends of trapez weir
   !     WSHAPE(NWEIR) -- integer, weir shape type
   !     WGEOM1(NWEIR) -- real, first item of shape geometry
   !     WGEOM2(NWEIR) -- real, second item of shape geometry
   !     WGEOM3(NWEIR) -- real, third item of shape geometry
   !     WGEOM4(NWEIR) -- real, fourth item of shape geometry

   !     NORIF         -- integer, number of orifices
   !     ONODE1(NORIF) -- integer, upstream node index
   !     ONODE2(NORIF) -- integer, downstream node index
   !     OTYPE(NORIF)  -- integer, orifice type code
   !     OOFF(NORIF)   -- real, amt o bottom is offset above the invert of inlet node
   !     OCD(NORIF)    -- real, orifice discharge coefficient
   !     OFLAP(NORIF)  -- integer, flap gate present: yes1 or no0
   !     ORAT(NORIF)   -- real, time in decimal hours to open orifice
   !     OSHAPE(NORIF) -- integer, orifice shape type
   !     OGEOM1(NORIF) -- real, first item of shape geometry
   !     OGEOM2(NORIF) -- real, second item of shape geometry
   !     OGEOM3(NORIF) -- real, third item of shape geometry
   !     OGEOM4(NORIF) -- real, fourth item of shape geometry

   !     DWWQFG        -- integer, dw water quality flag
   !     DWWQNM(2)     -- real, name of wq constituent
   !     DWWQUN        -- real, name of wq units
   !     DWDECA        -- real, wq decay rate

   IF (HYdrfg == 2) THEN
      !       initialize header flag to 0, for first time in
      DWhead = 0

      !       process values in table-type DYNAMIC-WAVE
      tbno = 20
      tbsb = 1
      nval = 7
      CALL itable(tbno, tbsb, nval, UUnits, ival)
      DTs = ival(1)
      NCond = ival(2)
      NNode = ival(3)
      DWunit = ival(4)
      NWeir = ival(5)
      NOrif = ival(6)
      DWwqfg = ival(7)

      !       check output file - if not open,
      !       then open it with a standard name
      IF (DWunit > 0) CALL hsckfl(DWunit)

      !       process values in table-type CONDUIT-PARM
      tbno = 36
      tbsb = 1
      nval = NCond * 7
      CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
      ic = 0
      DO i = 1, NCond
         ic = ic + 1
         WRITE(ctag4, 99004) rvald(ic)
         cnname1(i) = ctag4
         ic = ic + 1
         WRITE(ctag4, 99004) rvald(ic)
         cnname2(i) = ctag4
         ic = ic + 1
         CLenth(i) = rvald(ic)
         ic = ic + 1
         CMann(i) = rvald(ic)
         ic = ic + 1
         COff1(i) = rvald(ic)
         ic = ic + 1
         COff2(i) = rvald(ic)
         ic = ic + 1
         CQ0(i) = rvald(ic)
      END DO

      !       process values in table-type CONDUIT-XS
      tbno = 37
      tbsb = 1
      nval = NCond * 9
      CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
      ic = 0
      DO i = 1, NCond
         ic = ic + 1
         WRITE(ctag20, 99006)(rvald(j), j = ic, ic + 4)
         99006 FORMAT(5A4)
         csc(i) = ctag20
         ic = ic + 5
         CGeom1(i) = rvald(ic)
         ic = ic + 1
         CGeom2(i) = rvald(ic)
         ic = ic + 1
         CGeom3(i) = rvald(ic)
         ic = ic + 1
         CGeom4(i) = rvald(ic)
      END DO

      !       process values in table-type NODE-PARM
      tbno = 66
      tbsb = 1
      nval = NNode * 7
      CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
      ic = 0
      DO i = 1, NNode
         ic = ic + 1
         WRITE(ctag4, 99004) rvald(ic)
         NOdex(i) = rvald(ic)
         nname(i) = ctag4
         !          write(dwunit,*) RVALD(IC),NODEX(I),CTAG4
         !          write(dwunit,*) CTAG1(1),CTAG1(2),CTAG1(3),CTAG1(4)
         ic = ic + 1
         NElev(i) = rvald(ic)
         ic = ic + 1
         NDmax(i) = rvald(ic)
         ic = ic + 1
         NDinit(i) = rvald(ic)
         ic = ic + 1
         NPonda(i) = rvald(ic)
         ic = ic + 1
         NDwqin(i) = rvald(ic)
         ic = ic + 1
         NLocin(i) = rvald(ic)
         NDsurc(i) = 0.0
      END DO

      !       match each conduit node name to the corresp node
      DO i = 1, NCond
         ifound = 0
         DO j = 1, NNode
            !            write(messu,*) 'matching node names ',nname(j),cnname1(i)
            IF (nname(j) == cnname1(i)) THEN
               CNode1(i) = j
               ifound = 1
            END IF
         END DO
         IF (ifound/=1) THEN
            !           did not find this node, report error
            sgrp = 51
            ctag4 = cnname1(i)
            CALL omstc(i4, ctag1(1))
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
         ifound = 0
         DO j = 1, NNode
            IF (nname(j) == cnname2(i)) THEN
               CNode2(i) = j
               ifound = 1
            END IF
         END DO
         IF (ifound/=1) THEN
            !           did not find this node, report error
            sgrp = 52
            ctag4 = cnname2(i)
            CALL omstc(i4, ctag1(1))
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END DO

      !       convert each conduit name string into int equiv
      ifound = 0
      DO i = 1, NCond
         csc(i) = adjustl(csc(i))
         IF (trim(csc(i)) == "DUMMY") THEN
            CShape(i) = 1
            ifound = 1
         ELSE IF (trim(csc(i)) == "CIRCULAR") THEN
            CShape(i) = 2
            ifound = 1
         ELSE IF (trim(csc(i)) == "FILLED_CIRCULAR") THEN
            CShape(i) = 3
            ifound = 1
         ELSE IF (trim(csc(i)) == "RECT_CLOSED") THEN
            CShape(i) = 4
            ifound = 1
         ELSE IF (trim(csc(i)) == "RECT_OPEN") THEN
            CShape(i) = 5
            ifound = 1
         ELSE IF (trim(csc(i)) == "TRAPEZOIDAL") THEN
            CShape(i) = 6
            ifound = 1
         ELSE IF (trim(csc(i)) == "TRIANGULAR") THEN
            CShape(i) = 7
            ifound = 1
         ELSE IF (trim(csc(i)) == "PARABOLIC") THEN
            CShape(i) = 8
            ifound = 1
         ELSE IF (trim(csc(i)) == "POWERFUNC") THEN
            CShape(i) = 9
            ifound = 1
         ELSE IF (trim(csc(i)) == "RECT_TRIANG") THEN
            CShape(i) = 10
            ifound = 1
         ELSE IF (trim(csc(i)) == "RECT_ROUND") THEN
            CShape(i) = 11
            ifound = 1
         ELSE IF (trim(csc(i)) == "MOD_BASKET") THEN
            CShape(i) = 12
            ifound = 1
         ELSE IF (trim(csc(i)) == "HORIZ_ELLIPSE") THEN
            CShape(i) = 13
            ifound = 1
         ELSE IF (trim(csc(i)) == "VERT_ELLIPSE") THEN
            CShape(i) = 14
            ifound = 1
         ELSE IF (trim(csc(i)) == "ARCH") THEN
            CShape(i) = 15
            ifound = 1
         ELSE IF (trim(csc(i)) == "EGGSHAPED") THEN
            CShape(i) = 16
            ifound = 1
         ELSE IF (trim(csc(i)) == "HORSESHOE") THEN
            CShape(i) = 17
            ifound = 1
         ELSE IF (trim(csc(i)) == "GOTHIC") THEN
            CShape(i) = 18
            ifound = 1
         ELSE IF (trim(csc(i)) == "CATENARY") THEN
            CShape(i) = 19
            ifound = 1
         ELSE IF (trim(csc(i)) == "SEMIELLIPTICAL") THEN
            CShape(i) = 20
            ifound = 1
         ELSE IF (trim(csc(i)) == "BASKETHANDLE") THEN
            CShape(i) = 21
            ifound = 1
         ELSE IF (trim(csc(i)) == "SEMICIRCULAR") THEN
            CShape(i) = 22
            ifound = 1
         ELSE IF (trim(csc(i)) == "IRREGULAR") THEN
            CShape(i) = 23
            ifound = 1
         ELSE IF (trim(csc(i)) == "CUSTOM") THEN
            CShape(i) = 24
            ifound = 1
         ELSE IF (trim(csc(i)) == "FORCE_MAIN") THEN
            CShape(i) = 25
            ifound = 1
         END IF
         IF (ifound/=1) THEN
            !           did not find this conduit shape, report error
            sgrp = 53
            ctag20 = csc(i)
            CALL omstc(i20, ctag2(1))
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END DO

      !       weir tables
      IF (NWeir > 0) THEN
         !         process values in table-type WEIR-PARM
         tbno = 124
         tbsb = 1
         nval = NWeir * 9
         CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
         ic = 0
         DO i = 1, NWeir
            ic = ic + 1
            WRITE(ctag4, 99004) rvald(ic)
            cwname1(i) = ctag4
            ic = ic + 1
            WRITE(ctag4, 99004) rvald(ic)
            cwname2(i) = ctag4
            ic = ic + 1
            WRITE(ctag8, 99005)(rvald(j), j = ic, ic + 1)
            WType(i) = 1
            ctag8 = adjustl(ctag8)
            IF (ctag8 == "TRANSVER") THEN
               WType(i) = 1
            ELSE IF (ctag8 == "SIDEFLOW") THEN
               WType(i) = 2
            ELSE IF (trim(ctag8) == "V-NOTCH") THEN
               WType(i) = 3
            ELSE IF (trim(ctag8) == "TRAPEZ") THEN
               WType(i) = 4
            END IF
            ic = ic + 2
            WOff(i) = rvald(ic)
            ic = ic + 1
            WCd(i) = rvald(ic)
            ic = ic + 1
            WRITE(ctag4, 99004) rvald(ic)
            WFlap(i) = 0
            ctag4 = adjustl(ctag4)
            IF (trim(ctag4) == "YES") WFlap(i) = 1
            ic = ic + 1
            WEc(i) = INT(rvald(ic), KIND=KIND(WEc(i)))
            ic = ic + 1
            WCd2(i) = rvald(ic)
         END DO

         !         process values in table-type WEIR-XS
         tbno = 125
         tbsb = 1
         nval = NWeir * 7
         CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
         ic = 0
         DO i = 1, NWeir
            ic = ic + 1
            WRITE(cprior, 99012)(rvald(j), j = ic, ic + 2)
            WShape(i) = 5
            cprior = adjustl(cprior)
            IF (trim(cprior) == "RECT_OPEN") THEN
               WShape(i) = 5
            ELSE IF (trim(cprior) == "TRIANGULAR") THEN
               WShape(i) = 7
            ELSE IF (trim(cprior) == "TRAPEZOIDAL") THEN
               WShape(i) = 6
            END IF
            ic = ic + 3
            WGeom1(i) = rvald(ic)
            ic = ic + 1
            WGeom2(i) = rvald(ic)
            ic = ic + 1
            WGeom3(i) = rvald(ic)
            ic = ic + 1
            WGeom4(i) = rvald(ic)
         END DO

         !         match each weir node name to the corresp node
         DO i = 1, NWeir
            ifound = 0
            DO j = 1, NNode
               !             write(messu,*) 'matching node names ',nname(j),cnname1(i)
               IF (nname(j) == cwname1(i)) THEN
                  WNode1(i) = j
                  ifound = 1
               END IF
            END DO
            IF (ifound/=1) THEN
               !             did not find this node, report error
               sgrp = 51
               ctag4 = cwname1(i)
               CALL omstc(i4, ctag1(1))
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            ifound = 0
            DO j = 1, NNode
               IF (nname(j) == cwname2(i)) THEN
                  WNode2(i) = j
                  ifound = 1
               END IF
            END DO
            IF (ifound/=1) THEN
               !             did not find this node, report error
               sgrp = 52
               ctag4 = cwname2(i)
               CALL omstc(i4, ctag1(1))
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
         END DO
      END IF

      !       orifice tables
      IF (NOrif > 0) THEN
         !         process values in table-type ORIFICE-PARM
         tbno = 126
         tbsb = 1
         nval = NOrif * 8
         CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
         ic = 0
         DO i = 1, NOrif
            ic = ic + 1
            WRITE(ctag4, 99004) rvald(ic)
            coname1(i) = ctag4
            ic = ic + 1
            WRITE(ctag4, 99004) rvald(ic)
            coname2(i) = ctag4
            ic = ic + 1
            WRITE(ctag8, 99005)(rvald(j), j = ic, ic + 1)
            OType(i) = 1
            ctag8 = adjustl(ctag8)
            IF (trim(ctag8) == "BOTTOM") OType(i) = 2
            ic = ic + 2
            OOff(i) = rvald(ic)
            ic = ic + 1
            OCd(i) = rvald(ic)
            ic = ic + 1
            WRITE(ctag4, 99004) rvald(ic)
            OFlap(i) = 0
            ctag4 = adjustl(ctag4)
            IF (trim(ctag4) == "YES") OFlap(i) = 1
            ic = ic + 1
            ORat(i) = rvald(ic)
         END DO

         !         process values in table-type ORIFICE-XS
         tbno = 127
         tbsb = 1
         nval = NOrif * 7
         CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
         ic = 0
         DO i = 1, NOrif
            ic = ic + 1
            WRITE(cprior, 99012)(rvald(j), j = ic, ic + 2)
            OShape(i) = 2
            cprior = adjustl(cprior)
            IF (trim(cprior) == "RECT_CLOSED") OShape(i) = 4
            ic = ic + 3
            OGeom1(i) = rvald(ic)
            ic = ic + 1
            OGeom2(i) = rvald(ic)
            ic = ic + 1
            OGeom3(i) = rvald(ic)
            ic = ic + 1
            OGeom4(i) = rvald(ic)
         END DO

         !         match each orifice node name to the corresp node
         DO i = 1, NOrif
            ifound = 0
            DO j = 1, NNode
               !             write(messu,*) 'matching node names ',nname(j),coname1(i)
               IF (nname(j) == coname1(i)) THEN
                  ONode1(i) = j
                  ifound = 1
               END IF
            END DO
            IF (ifound/=1) THEN
               !             did not find this node, report error
               sgrp = 51
               ctag4 = coname1(i)
               CALL omstc(i4, ctag1(1))
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
            ifound = 0
            DO j = 1, NNode
               IF (nname(j) == coname2(i)) THEN
                  ONode2(i) = j
                  ifound = 1
               END IF
            END DO
            IF (ifound/=1) THEN
               !             did not find this node, report error
               sgrp = 52
               ctag4 = coname2(i)
               CALL omstc(i4, ctag1(1))
               CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            END IF
         END DO
      END IF

      !       dw water quality tables
      IF (DWwqfg > 0) THEN
         !         process values in table-type DW-POLLUTANT
         !          write(messu,*) 'reading dw-pollutant'
         tbno = 128
         tbsb = 1
         nval = 4
         CALL rtable(tbno, tbsb, nval, UUnits, rvald(1))
         DWwqnm(1) = rvald(1)
         DWwqnm(2) = rvald(2)
         DWwqun = rvald(3)
         DWdeca = rvald(4)
         !          write(messu,*) 'finished reading dw-pollutant'
         !          write(messu,*) DWWQNM(1),DWWQNM(2),DWWQUN,DWDECA
      END IF

      !     end of dynamic wave routing section
   END IF

   !     compute initial conditions

   IF (retcod == 0) THEN
      !       compute and echo initial values of point values

      IF ((NCats >= 1) .AND. (OUtlev > 2)) THEN
         !         echo header for initial category storages
         WRITE(MEssu, 99007)
         99007 FORMAT(/, " INITIAL STORAGES BY CATEGORY", /, " CATEGORY NAME   ", &
               "          CVOL")
         IF (UUnits == 1) THEN
            !           english units
            WRITE(MEssu, 99008)
            99008 FORMAT(25X, "AC-FT")
         ELSE
            !           metric units
            WRITE(MEssu, 99009)
            99009 FORMAT(27X, "MM3")
         END IF
         IF (icat > 0) THEN
            !           echo initial storage for single category category
            pcvol = REAL(CVol(icat) / vfact, KIND=KIND(pcvol))
            WRITE(MEssu, 99010) CAtnam(icat), pcvol
         ELSE IF (icat < 0) THEN
            !           echo initial storage for each listed category
            DO i = 1, -icat
               pcvol = REAL(CVol(cinit(i)) / vfact, KIND=KIND(pcvol))
               WRITE(MEssu, 99010) CAtnam(cinit(i)), pcvol
            END DO
         ELSE
            !           echo equal initial storage for all categories
            pcvol = eqvol / vfact
            WRITE(MEssu, 99011) pcvol
            99011 FORMAT(" ALL CATEGORIES", 4X, 1PE10.3)
         END IF
      END IF

      !       compute discharge rate(s) at start of run, based on init cond
      CALL disch(sclu, OUtlev)

      IF (AUx1fg >= 1) THEN
         !         find initial values of depth, surface area, average depth,
         !         top width, and hydraulic radius
         !           subroutine DISCH did not find current row
         IF (NOdfv == 0) CALL fndrow(NRows, NCols, RChtab, VOl, RChno, MEssu, MSgfl, sclu, DAtim, &
               & ROwpt, HYwcnt)
         rowadd = (ROwpt - 1) * NCols + 1
         CALL auxil(HYdrfg, NCols, RChtab, rowadd, VOl, STcor, LEn, RChno, MEssu, MSgfl, DAtim, &
               & sclu, AUx1fg, HYecnt, DEp, STage, SArea, AVdep, TWid, HRad)

         IF (OUtlev > 2) THEN
            !           echo aux1 state variable values
            WRITE(MEssu, 99013)
            99013 FORMAT(/, " AUXILIARY STATE VARIABLES - GROUP 1", /, &
                  &"        DEP     STAGE     SAREA     ", "AVDEP      TWID      HRAD")
            IF (UUnits == 1) THEN
               !             english units
               WRITE(MEssu, 99014)
               99014 FORMAT("         FT        FT     ACRES     ", "   FT        FT        FT")
            ELSE
               !             metric units
               WRITE(MEssu, 99015)
               99015 FORMAT("          M         M        HA     ", "    M         M         M")
            END IF

            psarea = SArea / afact
            WRITE(MEssu, 99016) DEp, STage, psarea, AVdep, TWid, HRad
            99016 FORMAT(" ", 1P6E10.3)
         END IF

         IF (AUx2fg == 1) THEN
            !           find initial values of average velocity and cross section
            IF (VOl > 0.0) THEN
               !             water in reach
               AVvel = REAL(LEn * RO / VOl, KIND=KIND(AVvel))
               AVsect = REAL(VOl / LEn, KIND=KIND(AVsect))
            ELSE
               !             reach dry
               AVvel = 0.0
               AVsect = 0.0
            END IF

            IF (OUtlev > 2) THEN
               !             echo aux2 state variable values
               WRITE(MEssu, 99017)
               99017 FORMAT(/, " AUXILIARY STATE VARIABLES - GROUP 2", /, &
                     "      AVVEL    AVSECT")
               IF (UUnits == 1) THEN
                  WRITE(MEssu, 99018)
                  99018 FORMAT("     FT/SEC       FT2")
                  !               english units
               ELSE
                  WRITE(MEssu, 99019)
                  99019 FORMAT("      M/SEC        M2")
                  !               metric units
               END IF
               WRITE(MEssu, 99020) AVvel, AVsect
               99020 FORMAT(" ", 1P2E10.3)
            END IF

            IF (AUx3fg == 1) THEN
               !             find initial values of bed shear stress and shear velocity
               CALL shear(LKfg, AVdep, AVvel, HRad, DB50, AKappa, GAm, GRav, SLope, UStar, TAu)
               IF (OUtlev > 2) THEN
                  !               echo aux3 state variable values
                  WRITE(MEssu, 99021)
                  99021 FORMAT(/, " AUXILIARY STATE VARIABLES - GROUP 3", /, &
                        "      USTAR       TAU")
                  IF (UUnits == 1) THEN
                     !                 english units
                     WRITE(MEssu, 99022)
                     99022 FORMAT("     FT/SEC    LB/FT2")
                  ELSE
                     !                 metric units
                     WRITE(MEssu, 99023)
                     99023 FORMAT("      M/SEC     KG/M2")
                  END IF
                  WRITE(MEssu, 99024) UStar, TAu
                  99024 FORMAT(" ", 1P2E10.3)
               END IF
            END IF
         END IF
      END IF
   ELSE
      !       no processing aux variables, problem with ftable
      WRITE(MEssu, 99025)
      99025 FORMAT(/, " AUXILIARY VARIABLES NOT PROCESSED DUE TO", " ERROR IN FTABLE")
   END IF

   IF (OUtlev > 1) THEN
      !       finished processing hydr
      WRITE(MEssu, 99026)
      99026 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION HYDR")
   END IF
   99004 FORMAT(a4)
   99005 FORMAT(2A4)
   99010 FORMAT(1X, a16, 2X, 1PE10.3)
   99012 FORMAT(3A4)

END SUBROUTINE phydr


SUBROUTINE catfrc(Outvol, Ncats, Nfrac, Mxusrc, Catf, Prifrc, Fracs, Cvolt, Cfrac, Covol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     Allocate a fixed outflow volume among categories according to priorities,
   !     user-specified fractions, and/or current storage fractions.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Outvol
   INTEGER, INTENT(IN) :: Ncats
   INTEGER, INTENT(IN) :: Nfrac
   INTEGER, INTENT(IN) :: Mxusrc
   INTEGER, INTENT(IN), DIMENSION(Mxusrc) :: Catf
   INTEGER, INTENT(IN), DIMENSION(Mxusrc) :: Prifrc
   REAL, INTENT(IN), DIMENSION(Mxusrc) :: Fracs
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Ncats) :: Cvolt
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Ncats) :: Cfrac
   REAL, INTENT(OUT), DIMENSION(Ncats) :: Covol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTVOL - outflow volume to be allocated
   !     NCATS  - number of categories active
   !     NFRAC  - if positive, the primary category for outflow; if negative,
   !              the number of categories specifed for outflow allocation
   !     MXUSRC - maximum number of user-specified category allocations
   !     CATF   - category of an allocation
   !     PRIFRC - priority of an allocation
   !     FRACS  - fraction of an allocation
   !     CVOLT  - volume of water in category above bed
   !     CFRAC  - fraction of total volume belonging to each category
   !     COVOL  - allocated outflow volumes for each category

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: avail, cfsum, frcsum, lovol, lvol, take, total
   INTEGER :: ic, ifv, levnd, levst, n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA r0/0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize
   lovol = Outvol
   CALL zipr(Ncats, r0, Covol)

   IF (Nfrac > 0) THEN
      !       allocate as much as possible to single specified category
      IF (lovol <= Cvolt(Nfrac)) THEN
         !         can take all from category
         Cvolt(Nfrac) = Cvolt(Nfrac) - lovol
         Covol(Nfrac) = REAL(Covol(Nfrac) + lovol, KIND=KIND(Covol(Nfrac)))
         lovol = 0.0
      ELSE
         !         take all of storage and get rest later from remaining categories
         lovol = lovol - Cvolt(Nfrac)
         Covol(Nfrac) = REAL(Covol(Nfrac) + Cvolt(Nfrac), KIND=KIND(Covol(Nfrac)))
         Cvolt(Nfrac) = 0.0
      END IF
   ELSE IF (Nfrac < 0) THEN
      !       use list of specified categories, from highest to lowest

      n = -Nfrac
      levnd = 0
      IF (lovol > 0.0) THEN
         !         need to allocate outflow volume

         !         begin do-until loop on levels

         !           look for end of priority level
         20 avail = 0.0
         ifv = levnd
         levst = levnd + 1
         Loop_1_1: DO
            ifv = ifv + 1
            avail = avail + Cvolt(Catf(ifv))
            IF (ifv >= n) THEN
               !               end of all levels
               levnd = ifv
               !               check if next is same level
            ELSE IF (Prifrc(ifv + 1)/=Prifrc(ifv)) THEN
               !                 next is not same level
               levnd = ifv
            END IF
            IF (levst <= levnd) THEN
               DO

                  !           now try to satisfy outflow from the current priority level
                  !           based on fractions

                  !           do-until outflow satisfied or available storage at level is gone

                  !             first sum up fractions to normalize
                  frcsum = 0.0
                  cfsum = 0.0
                  DO ifv = levst, levnd
                     ic = Catf(ifv)
                     IF (Cvolt(ic) > 0.0) THEN
                        !                 this category has remaining storage
                        frcsum = frcsum + Fracs(ifv)
                        cfsum = cfsum + Cfrac(ic)
                     END IF
                  END DO

                  !             now go back and take
                  total = 0.0
                  DO ifv = levst, levnd
                     ic = Catf(ifv)
                     IF (frcsum > 0.0) THEN
                        !                 user specified fractions
                        take = lovol * Fracs(ifv) / frcsum
                     ELSE IF (cfsum > 0.0) THEN
                        !                 use current fractions
                        take = lovol * Cfrac(ic) / cfsum
                     ELSE
                        !                 no water to take
                        take = 0.0
                     END IF
                     IF (Cvolt(ic) > take) THEN
                        !                 take all of this category's share
                        Covol(ic) = REAL(Covol(ic) + take, KIND=KIND(Covol(ic)))
                        avail = avail - take
                        total = total + take
                        Cvolt(ic) = Cvolt(ic) - take
                     ELSE
                        !                 take whatever is there
                        Covol(ic) = REAL(Covol(ic) + Cvolt(ic), KIND=KIND(Covol(ic)))
                        avail = avail - Cvolt(ic)
                        total = total + Cvolt(ic)
                        Cvolt(ic) = 0.0
                     END IF
                  END DO
                  lovol = lovol - total
                  !             end of loop iterating on a level
                  IF ((lovol <= 1.0E-5) .OR. (avail <= 1.0E-5)) THEN
                     !         end of loop on levels
                     IF ((lovol <= 1.0E-5) .OR. (levnd >= n)) EXIT Loop_1_1
                     GOTO 20
                  END IF
               END DO
            END IF
         END DO Loop_1_1
      END IF
   END IF

   IF (Nfrac/=0) THEN
      !       volume fractions have changed

      !       get total available
      lvol = 0.0
      DO ic = 1, Ncats
         lvol = lvol + Cvolt(ic)
      END DO
      DO ic = 1, Ncats
         IF (lvol > 0.0) THEN
            !           compute fraction
            Cfrac(ic) = Cvolt(ic) / lvol
         ELSE
            !           reset fraction
            Cfrac(ic) = 1.0 / Ncats
         END IF
      END DO
   END IF

   IF (lovol > 0.0) THEN
      !       now must use remaining categories at current storage fraction

      DO ic = 1, Ncats
         IF (Cvolt(ic) > 0.0) THEN
            !           use this category
            take = lovol * Cfrac(ic)
            IF (Cvolt(ic) > take) THEN
               !             take all
               Covol(ic) = REAL(Covol(ic) + take, KIND=KIND(Covol(ic)))
               Cvolt(ic) = Cvolt(ic) - take
            ELSE
               !             take what is there
               Covol(ic) = REAL(Covol(ic) + Cvolt(ic), KIND=KIND(Covol(ic)))
               Cvolt(ic) = 0.0
            END IF
         END IF
      END DO
   END IF

END SUBROUTINE catfrc


SUBROUTINE catsrt(Nval, Sortfg, Cats, Ival, Rval, Pos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Sort category priorities together.  Algorithm is modified from ASRT*.
   !     Low priority numbers are highest priority, but zero is lowest priority.
   !     Final arrays have highest priority first.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Sortfg
   INTEGER, INTENT(INOUT), DIMENSION(Nval) :: Cats
   INTEGER, INTENT(INOUT), DIMENSION(Nval) :: Ival
   REAL, INTENT(INOUT), DIMENSION(Nval) :: Rval
   INTEGER, INTENT(INOUT), DIMENSION(Nval) :: Pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NVAL   - number of values in each array to sort
   !     SORTFG - 1: sort integers only, 2: sort integers, then reals
   !     CATS   - array of category numbers
   !     IVAL   - array of integer values (integer priority or exit number)
   !     RVAL   - array of real values (real priority or fraction)
   !     POS    - array of positions

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ctmp, i, itmp, j
   REAL :: rtmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL asrti, asrtr, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 0
   CALL zipi(Nval, i, Pos)

   IF (Sortfg >= 1) THEN
      !       sort by integer

      !       first make zeroes a large number
      DO i = 1, Nval
         !           make a large number
         IF (Ival(i) == 0) Ival(i) = 32767
      END DO

      !       now sort in place
      i = 0
      CALL asrti(i, Nval, Ival, Pos)
      DO i = 1, Nval
         IF (Pos(i)/=i) THEN
            !           need to move, first save whats in target space
            ctmp = Cats(i)
            itmp = Ival(i)
            rtmp = Rval(i)
            !           move sorted data to target position
            Cats(i) = Cats(Pos(i))
            Ival(i) = Ival(Pos(i))
            Rval(i) = Rval(Pos(i))
            !           move temp data to source position
            Cats(Pos(i)) = ctmp
            Ival(Pos(i)) = itmp
            Rval(Pos(i)) = rtmp
            !           find the pointer to the other value we are moving
            j = i
            Loop_2_1: DO
               j = j + 1
               IF (Pos(j) == i) THEN
                  Pos(j) = Pos(i)
                  Pos(i) = i
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF
      END DO

      !       now return to zero
      DO i = 1, Nval
         !           set back to zero
         IF (Ival(i) == 32767) Ival(i) = 0
      END DO
   END IF

   IF (Sortfg >= 2) THEN
      !       sort by real

      !       first make zeroes a large number
      DO i = 1, Nval
         !           make a large number
         IF (Rval(i) == 0.0) Rval(i) = 1.0E30
      END DO

      i = 0
      CALL asrtr(i, Nval, Rval, Pos)
      DO i = 1, Nval
         IF (Pos(i)/=i) THEN
            !           need to move, first save whats in target space
            ctmp = Cats(i)
            itmp = Ival(i)
            rtmp = Rval(i)
            !           move sorted data to target position
            Cats(i) = Cats(Pos(i))
            Ival(i) = Ival(Pos(i))
            Rval(i) = Rval(Pos(i))
            !           move temp data to source position
            Cats(Pos(i)) = ctmp
            Ival(Pos(i)) = itmp
            Rval(Pos(i)) = rtmp
            !           find the pointer to the other value we are moving
            j = i
            Loop_2_2: DO
               j = j + 1
               IF (Pos(j) == i) THEN
                  Pos(j) = Pos(i)
                  Pos(i) = i
                  EXIT Loop_2_2
               END IF
            END DO Loop_2_2
         END IF
      END DO

      !       now return to zero
      DO i = 1, Nval
         !           set back to zero
         IF (Rval(i) >= 1.0E30) Rval(i) = 0.0
      END DO
   END IF

END SUBROUTINE catsrt


SUBROUTINE disch(Sclu, Outlev)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_category_state, ONLY: &
         catnam
   USE hspf_scratch_crhhd, ONLY: &
         cfvol, &
         cfvolc, &
         cfvolf, &
         cfvolp, &
         co, &
         cogtc, &
         cogte, &
         colind, &
         convf, &
         corel, &
         cotdgt, &
         cro, &
         cvol, &
         datim, &
         delts, &
         funct, &
         hywcnt, &
         irexit, &
         messu, &
         msgfl, &
         mxcat, &
         mxcusr, &
         mxexit, &
         ncats, &
         ncogt, &
         ncols, &
         nexits, &
         nodfv, &
         nrows, &
         o, &
         odfvfg, &
         odgtfg, &
         outdgt, &
         rchno, &
         rchtab, &
         ro, &
         rowpt, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the discharge rate(s) at the start of the run, based on
   !     initial conditions, or after an irrigation withdrawal, based
   !     on the new volume.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Outlev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SCLU   - cluster containing error and warning message details
   !     OUTLEV - run interpreter output level; set to zero for runtime calls

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   REAL :: a1, a2, rod1, rod2, v1, v2
   REAL(KIND=REAL64), DIMENSION(MXCAT) :: cfrac, coint
   REAL, DIMENSION(MXCAT) :: fco
   INTEGER :: fg, ic, ig, ix, n, rowad1, rowad2
   REAL, DIMENSION(MXEXIT) :: fo, od1, od2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA r0/0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL catfrc, demand, fndrow, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (NOdfv > 0) THEN
      !       one or more outflow rates depend on stored volume
      CALL fndrow(NRows, NCols, RChtab, VOl, RChno, MEssu, MSgfl, Sclu, DAtim, ROwpt, HYwcnt)

      !       get addresses, in RCHTAB of first elements in rows which
      !       bracket VOL
      rowad1 = (ROwpt - 1) * NCols + 1
      rowad2 = rowad1 + NCols

      !       find corresponding volumes
      v1 = RChtab(rowad1 + 2)
      v2 = RChtab(rowad2 + 2)

      !       find corresponding outflow demands
      CALL demand(NCols, RChtab(rowad1), NExits, ODfvfg, ODgtfg, COnvf, COlind, OUtdgt, FUnct, &
            & MXCAT, NCats, MXEXIT, COtdgt, VOl, DElts, od1, rod1)

      CALL demand(NCols, RChtab(rowad2), NExits, ODfvfg, ODgtfg, COnvf, COlind, OUtdgt, FUnct, &
            & MXCAT, NCats, MXEXIT, COtdgt, VOl, DElts, od2, rod2)

      !       interpolate
      a1 = REAL((v2 - VOl) / (v2 - v1), KIND=KIND(a1))
      a2 = 1.0 - a1
      DO ix = 1, NExits
         O(ix) = a1 * od1(ix) + a2 * od2(ix)
      END DO
      RO = a1 * rod1 + a2 * rod2
   ELSE
      !       no outflow demands have an f(vol) component
      CALL demand(NCols, RChtab, NExits, ODfvfg, ODgtfg, COnvf, COlind, OUtdgt, FUnct, MXCAT, &
            & NCats, MXEXIT, COtdgt, VOl, DElts, O, RO)
   END IF

   IF (NCats >= 1) THEN
      !       allocate initial flows among categories

      n = MXEXIT * NCats
      CALL zipr(n, r0, CO)
      CALL zipr(n, r0, COrel)
      CALL zipr(NCats, r0, CRo)
      DO ix = 1, NExits
         fo(ix) = O(ix)
      END DO

      !       find initial gt rates, and overall fvol rates for each exit
      DO ig = 1, NCogt
         ic = COgtc(ig)
         ix = COgte(ig)
         fg = abs(ODgtfg(ix))
         COrel(fg, ic) = COtdgt(fg, ic)
         CO(ix, ic) = CO(ix, ic) + COtdgt(fg, ic)
         CRo(ic) = CRo(ic) + COtdgt(fg, ic)
         fo(ix) = fo(ix) - COtdgt(fg, ic)
         !           prevent underflow
         IF (abs(fo(ix)) < O(ix) * 1.0E-5) fo(ix) = 0.0
      END DO

      IF (NOdfv > 0) THEN
         !         now allocate fvol rate

         !         compute storage fractions and set dummy max outflow
         DO ic = 1, NCats
            !           dummy max outflow
            coint(ic) = 1.0E30
            IF (VOl > 0.0) THEN
               !             compute fraction
               cfrac(ic) = CVol(ic) / VOl
            ELSE
               !             default fraction
               cfrac(ic) = 1.0 / NCats
            END IF
         END DO

         !         now compute initial category fvol rates
         DO ix = 1, NExits
            IF (ix/=IRexit) THEN
               !             normal fvol demand
               CALL catfrc(fo(ix), NCats, CFvol(ix), MXCUSR, CFvolc(1, ix), CFvolp(1, ix), &
                     & CFvolf(1, ix), coint, cfrac, fco)
               DO ic = 1, NCats
                  !               add this to initial gt rate
                  CO(ix, ic) = CO(ix, ic) + fco(ic)
                  CRo(ic) = CRo(ic) + fco(ic)
               END DO
            END IF
         END DO
      END IF
   END IF

   IF (Outlev > 2) THEN
      !       echo initial outflow rates
      WRITE(MEssu, 99001) RO

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " INITIAL TOTAL OUTFLOW RATE:   ", 1PE10.3)
      IF (NCats >= 1) THEN
         !         echo initial category outflow rates
         WRITE(MEssu, 99005)
         DO ic = 1, NCats
            WRITE(MEssu, 99006) CAtnam(ic), CRo(ic)
         END DO
      END IF
      IF (NExits > 1) THEN
         !         echo initial outflow by exit
         WRITE(MEssu, 99002)
         99002 FORMAT(/, " INITIAL OUTFLOWS THROUGH INDIVIDUAL EXITS:")
         WRITE(MEssu, 99003)(ix, ix = 1, NExits)
         99003 FORMAT(" EXIT", 13X, 12I10)
         WRITE(MEssu, 99004)(O(ix), ix = 1, NExits)
         99004 FORMAT(" FLOW", 13X, 1P12E10.3)
         IF (NCats >= 1) THEN
            !           echo initial category outflow rates
            WRITE(MEssu, 99005)
            DO ic = 1, NCats
               WRITE(MEssu, 99006) CAtnam(ic), (CO(ix, ic), ix = 1, NExits)
            END DO
         END IF
      END IF
   END IF
   99005 FORMAT("   BY CATEGORY")
   99006 FORMAT(1X, a16, 1X, 1P12E10.3)

END SUBROUTINE disch


SUBROUTINE ftable(Ftabno, Afact, Vfact, Nrows, Ncols, Rchtab, Vzerpt, Retcod)
   USE hspf_crintp_v1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process an FTABLE referred to in the input to the HYDR section
   !     of the RCHRES module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ftabno
   REAL, INTENT(IN) :: Afact
   REAL, INTENT(IN) :: Vfact
   INTEGER, INTENT(OUT) :: Nrows
   INTEGER, INTENT(OUT) :: Ncols
   REAL, INTENT(OUT), DIMENSION(1000) :: Rchtab
   INTEGER, INTENT(OUT) :: Vzerpt
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FTABNO - ftable number
   !     AFACT  - area conversion factor
   !     VFACT  - volume conversion factor
   !     NROWS  - number of rows in ftable
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     VZERPT - pointer to highest row for which volume is zero
   !     RETCOD - return code

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION INTERP1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: cextfg
   INTEGER :: dummy, errfg, extfg, i, i0, ibase, key, keynd, keyst, messu, msgfl, nc, no, nr, &
         & sclu, sgrp, valset
   REAL :: pdepth, pvol
   REAL, DIMENSION(8) :: rval
   REAL, DIMENSION(5) :: rval5
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getuci, getvec, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0

   messu = FIle(1)
   msgfl = FIle(15)
   sclu = 341

   Retcod = 0

   IF (OUtlev > 3) THEN
      !       processing message
      WRITE(messu, 99005) Ftabno

      !     + + + OUTPUT FORMATS + + +
      99005 FORMAT(/, " PROCESSING FTABLE NO. ", i3)
   END IF

   !     check that the reference is valid
   no = valno(NFtabs, TAbinx, Ftabno)
   IF (no == 0) THEN
      !       error - ftable referred to not found in ftable index
      CALL omsti(Ftabno)
      sgrp = 14
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      Retcod = 1
   ELSE
      !       ftable found - process it
      keyst = TAbinx(no, 2)
      keynd = TAbinx(no, 3)
      !         dump ftable records
      IF (OUtlev > 5) CALL dumper(keyst, keynd, messu)

      key = keyst
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99001, ERR=50) Nrows, Ncols

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2I5)
      GOTO 100
      !         error - invalid numeric input
      50 CALL omsti(Ftabno)
      i = 10
      CALL omstc(i, ucibf1)
      sgrp = 28
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      Retcod = 2

      !       check to see if this is the new extended format ftable
      100 extfg = 0
      READ(ucibf, 99002, ERR=150) cextfg
      99002 FORMAT(14X, a1)
      !         this is the extended format ftable
      IF (cextfg == "E") extfg = 1

      !       check values from heading
      150 IF (Nrows <= 0) THEN
         !         no rows
         errfg = 1
      ELSE IF (Ncols < 3 .OR. Ncols > 8) THEN
         !         not enough or too many columns
         errfg = 1
      ELSE
         dummy = Ncols * Nrows
         IF (dummy > 1000) THEN
            !           too much space required
            errfg = 1
         ELSE
            !           heading values ok
            errfg = 0
         END IF
      END IF
      !         too many columns for extended format version
      IF (extfg == 1 .AND. Ncols > 5) errfg = 2

      IF (errfg == 1) THEN
         !         error - ftable must have one or more rows, between three
         !         and eight columns and not more than 1000 values
         CALL omsti(Ftabno)
         CALL omsti(Nrows)
         CALL omsti(Ncols)
         sgrp = 15
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
         Retcod = 2
      ELSE IF (errfg == 2) THEN
         !         error for extended format - ftable must have one or more rows,
         !         between three and five columns and not more than 1000 values
         CALL omsti(Ftabno)
         CALL omsti(Nrows)
         CALL omsti(Ncols)
         sgrp = 45
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
         Retcod = 2
      ELSE
         !         process the ftable
         errfg = 0
         pdepth = 0.0
         pvol = 0.0

         !         dountil nr= nrows or errfg= 1
         Vzerpt = 0
         nr = 0
         Loop_1_1: DO
            nr = nr + 1
            IF (key == keynd) THEN
               !             error - no. of rows spec'd for ftable puts it beyond
               !             its end delimiter
               errfg = 1
               CALL omsti(Ftabno)
               CALL omsti(Nrows)
               CALL omsti(keynd)
               sgrp = 16
               CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               Retcod = 3
            ELSE
               !             process the row
               CALL getuci(i0, key, ucibf)
               IF (FIle(7) > 0) THEN
                  !               pest supplemental file in use
                  !               see if this record needs updating
                  CALL getvec(messu, msgfl, Ncols, i0, OUtlev, ucibf, rval, ECount, valset)
               ELSE
                  !               no pest supplemental file in use
                  valset = 0
               END IF

               IF (extfg == 0) THEN
                  !               normal ftable format
                  IF (valset == 0) THEN
                     !                 no values from pest sup file
                     READ(ucibf, 99003, ERR=152) rval
                     99003 FORMAT(8F10.0)
                  END IF
                  GOTO 155
                  !                 error - invalid numeric input
                  152 CALL omsti(nr)
                  CALL omsti(Ftabno)
                  i = 80
                  CALL omstc(i, ucibf1)
                  sgrp = 29
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  Retcod = 4
               ELSE
                  !               extended format ftable
                  IF (valset == 0) THEN
                     !                 no values from pest sup file
                     READ(ucibf, 99004, ERR=154) rval5
                     99004 FORMAT(5F15.0)
                     rval(1) = rval5(1)
                     rval(2) = rval5(2)
                     rval(3) = rval5(3)
                     rval(4) = rval5(4)
                     rval(5) = rval5(5)
                     rval(6) = 0.0
                     rval(7) = 0.0
                     rval(8) = 0.0
                  END IF
                  GOTO 155
                  !                 error - invalid numeric input
                  154 CALL omsti(nr)
                  CALL omsti(Ftabno)
                  i = 80
                  CALL omstc(i, ucibf1)
                  sgrp = 29
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  Retcod = 4
               END IF

               !             check values are not negative
               155 errfg = 0
               DO nc = 1, Ncols
                  !                 negative value
                  IF (rval(nc) < 0.0) errfg = 1
               END DO

               IF (errfg == 1) THEN
                  !               error - negative value
                  CALL omsti(Ftabno)
                  CALL omsti(nr)
                  sgrp = 17
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  Retcod = 4
               END IF

               !             check that depth and volume are not decreasing
               IF (rval(1) < pdepth .OR. rval(3) < pvol) THEN
                  !               error
                  CALL omsti(nr)
                  CALL omsti(Ftabno)
                  sgrp = 18
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  Retcod = 5
               END IF

               !             if (rval(3).ne.0.0) then
               !               update value which points to highest row for which
               !               volume is zero
               IF (rval(3) <= 1.0E-10) Vzerpt = nr

               !             remember depth and volume for processing next row
               pdepth = rval(1)
               pvol = rval(3)

               !             convert values to internal units
               !             area
               rval(2) = rval(2) * Afact
               !             volume
               rval(3) = rval(3) * Vfact

               !             store values in rchtab(*)
               ibase = (nr - 1) * Ncols
               DO nc = 1, Ncols
                  Rchtab(ibase + nc) = rval(nc)
               END DO
            END IF
            !           loop back for more rows
            IF (nr == Nrows .OR. errfg == 1) THEN

               IF (Vzerpt == 0) THEN
                  !           error - ftable must have at least one row with zero volume
                  CALL omsti(Ftabno)
                  CALL omsti(Vzerpt)
                  sgrp = 19
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  Retcod = 6
               END IF
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
   END IF

   IF (OUtlev > 3) THEN
      WRITE(messu, 99006) Ftabno
      99006 FORMAT(/, " FINISHED PROCESSING FTABLE NO. ", i3)
   END IF

END SUBROUTINE ftable


SUBROUTINE ftbwdm(Ftabno, Ftbdsn, Afact, Vfact, Uunits, Nrows, Ncols, Rchtab, Vzerpt, Retcod)
   USE hspf_crintp_v1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a wdms ftable referred to in the input to the hydr section
   !     of the rchres module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ftabno
   INTEGER, INTENT(IN) :: Ftbdsn
   REAL, INTENT(IN) :: Afact
   REAL, INTENT(IN) :: Vfact
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(OUT) :: Nrows
   INTEGER, INTENT(OUT) :: Ncols
   REAL, INTENT(OUT), DIMENSION(1000) :: Rchtab
   INTEGER, INTENT(OUT) :: Vzerpt
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FTABNO - ftable number
   !     FTBDSN - ftable dataset number
   !     AFACT  - area conversion factor
   !     VFACT  - volume conversion factor
   !     UUNITS - system of units   1-english, 2-metric
   !     NROWS  - number of rows in ftable
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     VZERPT - pointer to highest row for which volume is zero
   !     RETCOD - return code

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION INTERP1 + + +

   !  + + + SAVES + + +
   CHARACTER(16), SAVE :: tabnam

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(16) :: acol, alen, tcol, tlen
   INTEGER :: aflds, agrp, aqnu, arecol, aspa, datflg, depcol, dummy, errfg, fstcol, i, i1, lrec, &
         & lstcol, messu, msgfl, nr, sclu, sgrp, tbcnt, tflds, tgrp, tgrppt, tqnu, volcol, &
         & wdmsfl
   INTEGER, DIMENSION(4) :: anum, tnum
   CHARACTER(1), DIMENSION(16) :: atyp, ttyp
   CHARACTER(1), DIMENSION(2) :: mfid
   CHARACTER(16) :: mtbnam
   REAL :: pdepth, pvol
   REAL, DIMENSION(200) :: tbrbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tabnam/"FTABLE          "/

   !  + + + EXTERNALS + + +
   EXTERNAL chkwdm, omsg, omsti, wdtbfx, wdtbsp, wtbget

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   messu = FIle(1)
   wdmsfl = FIle(14)
   msgfl = FIle(15)
   sclu = 341

   Retcod = 0
   i1 = 1
   datflg = 1

   IF (OUtlev > 3) THEN
      !       processing message
      WRITE(messu, 99001) Ftbdsn, Ftabno

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING WDMS FTABLE: DSN NO. ", i3, ";  TABLE NO. ", i3)
   END IF

   !     initialize wdms file if wdmsfl is being used in this run
   IF (wdmsfl == 0) THEN
      !       error - wdms file not available, cannot process ftable
      CALL omsti(Ftbdsn)
      CALL omsti(Ftabno)
      sgrp = 20
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      Retcod = 1
   ELSE
      !       check wdms file and initialize wdms routines
      CALL chkwdm(wdmsfl, messu, msgfl, ECount)

      !       check that the table dataset exists and contains table ftabno
      CALL wdtbfx(wdmsfl, Ftbdsn, Ftabno, tabnam, tbcnt, lrec, tgrppt, mfid, tgrp, tqnu, Nrows, &
            & Retcod)

      IF (Retcod/=0) THEN
         !         error - dataset does not exist in wdms file, or is not
         !         a table dataset, or specified table is not in dataset
         CALL omsti(Ftbdsn)
         CALL omsti(Ftabno)
         sgrp = 21
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      ELSE
         !         process ftable dataset
         CALL wdtbsp(msgfl, tgrp, tqnu, mtbnam, tflds, ttyp, tlen, tcol, Ncols, tnum, agrp, aqnu, &
               & aflds, atyp, alen, acol, aspa, anum, Retcod)

         IF (Retcod/=0) THEN
            !           program bug
            CALL omsti(Ftbdsn)
            CALL omsti(Ftabno)
            CALL omsti(Retcod)
            sgrp = 26
            CALL omsg(messu, msgfl, sclu, sgrp, ECount)
         ELSE
            !           get table data
            CALL wtbget(wdmsfl, Ftbdsn, tabnam, Ftabno, datflg, i1, Nrows, i1, Ncols, tbrbuf, &
                  & Retcod)

            IF (Retcod/=0) THEN
               !             program bug
               CALL omsti(Ftbdsn)
               CALL omsti(Ftabno)
               CALL omsti(Retcod)
               sgrp = 27
               CALL omsg(messu, msgfl, sclu, sgrp, ECount)
            ELSE
               !             process ftable
               IF (OUtlev > 5) THEN
                  !               print ftable
                  !               call wtbprt
                  !               above not implemented, so use decode routine and write
                  !               ix= nrows*ncols
                  !               call wtbdcd (tflds,tnum,nrows,ncols,tlen,ttyp,tcol,
                  !    I                       tbrbuf,ix,
                  !    O                       tbcbuf,retcod)

                  IF (Uunits == 1) THEN
                     !                 english units
                     IF (Ncols <= 4) THEN
                        !                   one discharge column
                        WRITE(messu, 99004)
                        WRITE(messu, 99008)
                        99008 FORMAT("       (ft)   (acres)    (ac-ft)    (ft3/s)")
                     ELSE IF (Ncols == 5) THEN
                        !                   two discharge columns
                        WRITE(messu, 99005)
                        WRITE(messu, 99009)
                        99009 FORMAT("       (ft)   (acres)    (ac-ft)    (ft3/s)", &
                              "    (ft3/s)")
                     ELSE IF (Ncols == 6) THEN
                        !                   three discharge columns
                        WRITE(messu, 99006)
                        WRITE(messu, 99010)
                        99010 FORMAT("       (ft)   (acres)    (ac-ft)    (ft3/s)", &
                              &"    (ft3/s)    (ft3/s)")
                     ELSE IF (Ncols == 7) THEN
                        !                   four discharge columns
                        WRITE(messu, 99007)
                        WRITE(messu, 99011)
                        99011 FORMAT("       (ft)   (acres)    (ac-ft)    (ft3/s)", &
                              &"    (ft3/s)    (ft3/s)    (ft3/s)")
                     END IF
                  ELSE IF (Uunits == 2) THEN
                     !                 metric units
                     IF (Ncols <= 4) THEN
                        !                   one discharge column
                        WRITE(messu, 99004)
                        WRITE(messu, 99012)
                        99012 FORMAT("        (m)      (ha)      (Mm3)     (m3/s)")
                     ELSE IF (Ncols == 5) THEN
                        !                   two discharge columns
                        WRITE(messu, 99005)
                        WRITE(messu, 99013)
                        99013 FORMAT("        (m)      (ha)      (Mm3)     (m3/s)", &
                              "     (m3/s)")
                     ELSE IF (Ncols == 6) THEN
                        !                   three discharge columns
                        WRITE(messu, 99006)
                        WRITE(messu, 99014)
                        99014 FORMAT("        (m)      (ha)      (Mm3)     (m3/s)", &
                              &"     (m3/s)     (m3/s)")
                     ELSE IF (Ncols == 7) THEN
                        !                   four discharge columns
                        WRITE(messu, 99007)
                        WRITE(messu, 99015)
                        99015 FORMAT("        (m)      (ha)      (Mm3)     (m3/s)", &
                              &"     (m3/s)     (m3/s)     (m3/s)")
                     END IF
                  END IF
                  !               write out ftable values
                  DO nr = 1, Nrows
                     fstcol = (nr - 1) * Ncols + 1
                     lstcol = nr * Ncols
                     WRITE(messu, 99003)(tbrbuf(i), i = fstcol, lstcol)
                     99003 FORMAT(" ", f10.3, f10.2, 5(1X, 1PE10.3))
                  END DO
               END IF

               !             check the ftable dimensions
               IF (Nrows <= 0) THEN
                  !               no rows
                  errfg = 1
               ELSE IF (Ncols < 3 .OR. Ncols > 8) THEN
                  !               not enough or too many columns
                  errfg = 1
               ELSE
                  dummy = Ncols * Nrows
                  IF (dummy > 1000) THEN
                     !                 too much space required
                     errfg = 1
                  ELSE
                     !                 heading values ok
                     errfg = 0
                  END IF
               END IF

               IF (errfg == 1) THEN
                  !               error - ftable must have one or more rows, between three
                  !               and eight columns and not more than 1000 values
                  CALL omsti(Ftbdsn)
                  CALL omsti(Ftabno)
                  CALL omsti(Nrows)
                  CALL omsti(Ncols)
                  sgrp = 22
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  Retcod = 2
               ELSE
                  !               check ftable data
                  Vzerpt = 0
                  pdepth = 0.0
                  pvol = 0.0
                  nr = 0
                  Loop_1_1: DO
                     !                 process a row
                     nr = nr + 1
                     fstcol = (nr - 1) * Ncols + 1
                     lstcol = nr * Ncols
                     errfg = 0

                     !                 check values are not negative
                     DO i = fstcol, lstcol
                        !                     value is negative
                        IF (tbrbuf(i) < 0.0) errfg = 1
                     END DO

                     IF (errfg == 1) THEN
                        !                   error - negative value
                        CALL omsti(Ftbdsn)
                        CALL omsti(Ftabno)
                        CALL omsti(nr)
                        sgrp = 23
                        CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                        Retcod = 3
                     END IF

                     !                 check depth and volume
                     depcol = fstcol
                     volcol = fstcol + 2
                     arecol = fstcol + 1
                     IF (tbrbuf(depcol) < pdepth .OR. tbrbuf(volcol) < pvol) THEN
                        !                   error - depth and/or volume is decreasing
                        CALL omsti(Ftbdsn)
                        CALL omsti(Ftabno)
                        CALL omsti(nr)
                        sgrp = 24
                        CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                        Retcod = 4
                     END IF

                     !                   update value which points to highest row for which
                     !                   volume is zero
                     IF (tbrbuf(volcol) <= 1.0E-10) Vzerpt = nr

                     !                 remember depth and volume for processing next row
                     pdepth = tbrbuf(depcol)
                     pvol = tbrbuf(volcol)

                     !                 convert values to internal units
                     !                 area
                     tbrbuf(arecol) = tbrbuf(arecol) * Afact
                     !                 volume
                     tbrbuf(volcol) = tbrbuf(volcol) * Vfact

                     !                 store values in rchtab(*)
                     DO i = fstcol, lstcol
                        Rchtab(i) = tbrbuf(i)
                     END DO
                     !                 loop back form more rows if needed
                     IF (nr == Nrows .OR. errfg == 1) THEN

                        IF (Vzerpt == 0) THEN
                           !                 ftable must have at least one row with zero volume
                           CALL omsti(Ftbdsn)
                           CALL omsti(Ftabno)
                           CALL omsti(Vzerpt)
                           sgrp = 25
                           CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                           Retcod = 5
                        END IF
                        EXIT Loop_1_1
                     END IF
                  END DO Loop_1_1
               END IF
            END IF
         END IF
      END IF
   END IF

   IF (OUtlev > 3) THEN
      !       end processing message
      WRITE(messu, 99002) Ftbdsn, Ftabno
      99002 FORMAT(/, " FINISHED PROCESSING WDMS FTABLE: DSN NO. ", i3, ";  TABLE NO. ", i3)
   END IF
   99004 FORMAT(/, "      DEPTH      AREA     VOLUME      DISCH")
   99005 FORMAT(/, "      DEPTH      AREA     VOLUME      DISCH", "      DISCH")
   99006 FORMAT(/, "      DEPTH      AREA     VOLUME      DISCH", "      DISCH      DISCH")
   99007 FORMAT(/, "      DEPTH      AREA     VOLUME      DISCH", &
         &"      DISCH      DISCH      DISCH")

END SUBROUTINE ftbwdm


SUBROUTINE hydr
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhhd, ONLY: &
         akappa, &
         aux1fg, &
         aux2fg, &
         aux3fg, &
         avdep, &
         avsect, &
         avvel, &
         cdfvol, &
         cevap, &
         cevapc, &
         cevapf, &
         cevapp, &
         cfvol, &
         cfvolc, &
         cfvolf, &
         cfvolp, &
         cgeom1, &
         cgeom2, &
         cgeom3, &
         cgeom4, &
         civlfp, &
         civol, &
         clenth, &
         cmann, &
         cnode1, &
         cnode2, &
         co, &
         codgtx, &
         coff1, &
         coff2, &
         cogtc, &
         cogte, &
         cogtp, &
         coks, &
         colifp, &
         colind, &
         convf, &
         convfm, &
         corel, &
         cotdgt, &
         covol, &
         cprec, &
         cprecc, &
         cprecf, &
         cq0, &
         cqic, &
         cro, &
         crovol, &
         cshape, &
         cvol, &
         datim, &
         day, &
         dayfg, &
         db50, &
         delts, &
         dep, &
         dts, &
         dwdeca, &
         dwhead, &
         dwunit, &
         dwwqfg, &
         dwwqnm, &
         dwwqun, &
         facta1, &
         funct, &
         gam, &
         grav, &
         hrad, &
         hydrfg, &
         hyecnt, &
         hywcnt, &
         idwfp, &
         idwqfp, &
         idwwq, &
         irexit, &
         irminv, &
         ivl1, &
         ivol, &
         ivoldw, &
         ivolfp, &
         ks, &
         len, &
         lkfg, &
         messu, &
         mon, &
         msgfl, &
         mxcat, &
         mxcusr, &
         mxexit, &
         ncats, &
         ncogt, &
         ncols, &
         ncond, &
         ndays, &
         ndinit, &
         ndmax, &
         ndsurc, &
         ndwqin, &
         nelev, &
         nexits, &
         nlocin, &
         nnode, &
         nodex, &
         nodfv, &
         norif, &
         nponda, &
         nqin, &
         nrows, &
         nweir, &
         nxtmon, &
         o, &
         ocd, &
         odfvfg, &
         odgtfg, &
         odgtfp, &
         oflap, &
         ogeom1, &
         ogeom2, &
         ogeom3, &
         ogeom4, &
         onode1, &
         onode2, &
         ooff, &
         orat, &
         os, &
         oshape, &
         otype, &
         outdgt, &
         ovol, &
         pevfp, &
         potev, &
         prec, &
         precfp, &
         previ2, &
         previn, &
         prevw2, &
         prevwq, &
         prsupy, &
         rchno, &
         rchtab, &
         rirwdl, &
         ro, &
         rodwwq, &
         ros, &
         rovol, &
         rowpt, &
         sarea, &
         slope, &
         stage, &
         stcor, &
         tau, &
         twid, &
         ustar, &
         uunits, &
         vconfg, &
         vol, &
         volev, &
         vols, &
         vzerpt, &
         wcd, &
         wcd2, &
         wec, &
         wflap, &
         wgeom1, &
         wgeom2, &
         wgeom3, &
         wgeom4, &
         wnode1, &
         wnode2, &
         woff, &
         wshape, &
         wtype
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the hydraulic behavior of a reach or mixed reservoir
   !     double precision variables - VOL,VOLS,VOLT.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(MXCUSR) :: catpos
   REAL(KIND=REAL64) :: ccorr, ckvol, volt
   REAL(KIND=REAL64), DIMENSION(MXCAT) :: cfrac, cvolt
   REAL, DIMENSION(MXCAT) :: cirrwd, cvolev
   REAL, DIMENSION(MXEXIT, MXCAT) :: corels, cotdgs
   REAL :: demvol, irrdem, lrovel, rtmp, sas, volpev
   INTEGER :: fg, i, ic, ix, j, n, rowadd, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL auxil, catfrc, catsrt, disch, dwrout, fndrow, norout, omsg, omstd, omsti, omstr, &
         & route, shear

   !     + + + HISTORY + + +
   !     2005  BRB added potential et to output summaries
   !     2013  PBD added dynamic wave routing algorithm

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     message file cluster
   sclu = 341

   IF (NCats >= 1) THEN
      !       sort category specifications

      !       evaporation
      IF (CEvap < 0) THEN
         !         sort by priority
         n = -CEvap
         i = 1
         CALL catsrt(n, i, CEvapc, CEvapp, CEvapf, catpos)
      END IF

      !       fvol
      DO ix = 1, NExits
         IF (CFvol(ix) < 0) THEN
            !           sort by priority
            n = -CFvol(ix)
            i = 1
            CALL catsrt(n, i, CFvolc(1, ix), CFvolp(1, ix), CFvolf(1, ix), catpos)
         END IF
      END DO

      !       gt
      IF (NCogt > 0) THEN
         !         sort by exit, then by priority
         i = 2
         CALL catsrt(NCogt, i, COgtc, COgte, COgtp, catpos)
      END IF
   END IF

   IF (IRexit >= 1) THEN
      !       irrigation exit is set

      IF (RIrwdl > 0.0) THEN
         !         irrigation withdrawal is being made

         !         set new volume
         VOl = VOl - RIrwdl
         !           correct for roundoff error
         IF (VOl < IRminv) VOl = IRminv

         IF (NCats >= 1) THEN
            !           allocate categories for irrigation withdrawal

            !           first set prior category volume fractions
            DO ic = 1, NCats
               IF (VOl > 0) THEN
                  !               fraction of total belonging to this category
                  cfrac(ic) = CVol(ic) / VOl
               ELSE
                  !               set fraction to default
                  cfrac(ic) = 1.0 / NCats
               END IF
            END DO

            !           now do actual allocation
            rtmp = REAL(RIrwdl, KIND=KIND(rtmp))
            CALL catfrc(rtmp, NCats, CFvol(IRexit), MXCUSR, CFvolc(1, IRexit), CFvolp(1, IRexit), &
                  & CFvolf(1, IRexit), CVol, cfrac, cirrwd)
         END IF

         !         recalculate other state variables needed for interval initial values
         i = 0
         CALL disch(sclu, i)
         IF (AUx1fg >= 1) THEN
            !           recompute surface area and depth for later calculations
            CALL fndrow(NRows, NCols, RChtab, VOl, RChno, MEssu, MSgfl, sclu, DAtim, ROwpt, &
                  & HYwcnt)
            rowadd = (ROwpt - 1) * NCols + 1
            CALL auxil(HYdrfg, NCols, RChtab, rowadd, VOl, STcor, LEn, RChno, MEssu, MSgfl, DAtim, &
                  & sclu, AUx1fg, HYecnt, DEp, STage, SArea, AVdep, TWid, HRad)
         END IF

         !         set outflow demand for irrigation exit
         irrdem = REAL(RIrwdl / DElts, KIND=KIND(irrdem))
      ELSE
         !         no irrigation withdrawal
         irrdem = 0.0
         !         recompute total routed outflow rate
         RO = 0.0
         DO ix = 1, NExits
            IF (ix/=IRexit) RO = RO + O(ix)
         END DO
      END IF
   END IF

   !     save values of state variables at start of interval
   VOls = VOl
   sas = SArea
   ROs = RO
   DO ix = 1, NExits
      IF (ix == IRexit) THEN
         !         routing doesn't depend on previous irrigation withdrawal
         OS(ix) = 0.0
      ELSE
         !         normal demand
         OS(ix) = O(ix)
      END IF
      DO ic = 1, NCats
         cotdgs(ix, ic) = COtdgt(ix, ic)
         corels(ix, ic) = COrel(ix, ic)
      END DO
   END DO

   !     inputs to reach (if any)

   IF (NCats > 0) THEN
      !       look for category input into this reach
      IVol = 0.0
      DO ic = 1, NCats
         IF (CIvlfp(ic) > 0) THEN
            !           inflow for this category
            CIvol(ic) = PAd(CIvlfp(ic) + IVl1)
            !           also increment total inflow volume
            IVol = IVol + CIvol(ic)
         ELSE
            !           no inflow for this category
            CIvol(ic) = 0.0
         END IF
      END DO
      !       no categories, so use general inflow
   ELSE IF (IVolfp > 0) THEN
      !         get volume of inflow entering thru gate inflo
      IVol = PAd(IVolfp + IVl1)
   ELSE
      !         no inflow thru gate inflo
      IVol = 0.0
   END IF

   IF (HYdrfg == 2) THEN
      !       using new dynamic wave routing algorithm
      !       set ivol to the sum of ivoldw at each node
      IVol = 0.0
      DO j = 1, NNode
         !C         get input volume at each node
         i = int(NLocin(j))
         IF (i > 0 .AND. i <= NNode) THEN
            !             increment total inflow volume
            IF (IDwfp(i) > 0) IVol = IVol + PAd(IDwfp(i) + IVl1)
         END IF
      END DO
   END IF

   !     calculate volume of water in system after inflow only
   volt = VOls + IVol

   IF (NCats >= 1) THEN
      !       adjust category volumes
      DO ic = 1, NCats
         cvolt(ic) = CVol(ic) + CIvol(ic)
         IF (volt > 0) THEN
            !           fraction of total belonging to this category
            cfrac(ic) = cvolt(ic) / volt
         ELSE
            !           set fraction to default
            cfrac(ic) = 1.0 / NCats
         END IF
      END DO
   END IF

   IF (PRecfp > 0 .AND. AUx1fg/=0) THEN
      !       find quantity of water contributed by precip on surface
      PRec = PAd(PRecfp + IVl1)
      PRsupy = PRec * sas

      !       calc volume in reach after inflow and precip
      volt = volt + PRsupy

      IF (NCats >= 1) THEN
         !         adjust category volumes within reach for precip
         IF (CPrec == 0) THEN
            !           prorate among all categories by fraction
            DO ic = 1, NCats
               cvolt(ic) = cvolt(ic) + (PRsupy * cfrac(ic))
            END DO
         ELSE
            IF (CPrec > 0) THEN
               !             all precip to one category
               cvolt(CPrec) = cvolt(CPrec) + PRsupy
            ELSE IF (CPrec < 0) THEN
               !             use given fractions
               DO i = 1, -CPrec
                  cvolt(CPrecc(i)) = cvolt(CPrecc(i)) + PRsupy * CPrecf(i)
               END DO
            END IF

            IF (volt > 0) THEN
               !             adjust fraction of total belonging to each category
               DO ic = 1, NCats
                  IF (volt > 0) THEN
                     !                 fraction of total belonging to this category
                     cfrac(ic) = cvolt(ic) / volt
                  ELSE
                     !                 set fraction to default
                     cfrac(ic) = 1.0 / NCats
                  END IF
               END DO
            END IF

         END IF
      END IF
   ELSE
      !       no water contributed by precip on surface
      PRsupy = 0.0
   END IF

   IF (PEvfp > 0 .AND. AUx1fg/=0) THEN
      !       subtract evaporation, determine potential
      POtev(1) = PAd(PEvfp + IVl1)
      volpev = POtev(1) * sas
      IF (volpev >= volt) THEN
         !         evap has emptied the reach, all current volume to evap
         VOlev = REAL(volt, KIND=KIND(VOlev))
         volt = 0.0
         IF (NCats >= 1) THEN
            !           all categories empty
            DO ic = 1, NCats
               cvolt(ic) = 0.0
               cfrac(ic) = 1.0 / NCats
            END DO
         END IF
      ELSE
         !         take out just what was required, adjust volume in reach
         VOlev = volpev
         volt = volt - VOlev
         !           adjust category volumes
         IF (NCats >= 1) CALL catfrc(VOlev, NCats, CEvap, MXCUSR, CEvapc, CEvapp, CEvapf, cvolt, &
               & cfrac, cvolev)
      END IF

   ELSE
      !       dont consider evap
      VOlev = 0.0
   END IF

   !     get any input time series which govern outflow demands
   DO ix = 1, NExits
      fg = abs(ODgtfg(ix))
      IF (fg > 0) THEN
         !         there is a gt demand for this exit
         IF (NCats >= 1) THEN
            !           check for separate category demand time series
            OUtdgt(fg) = 0.0
            DO ic = 1, NCats
               IF (COdgtx(fg, ic) > 0) THEN
                  !               an outflow demand has a component derived directly
                  !               from an input time series
                  COtdgt(fg, ic) = PAd(COdgtx(fg, ic) + IVl1)
                  OUtdgt(fg) = OUtdgt(fg) + COtdgt(fg, ic)
               END IF
            END DO
            !           an outflow demand has a component derived directly
            !           from a single input time series
         ELSE IF (ODgtfp(fg) > 0) THEN
            !             a time series was provided for this outflow demand
            OUtdgt(fg) = PAd(ODgtfp(fg) + IVl1)
         END IF
      END IF

      !         an outflow demand has a component f(vol), where the function
      !         f varies with time - time series colind indicates which pair
      !         of columns in rchtab must be used to evaluate f(vol)
      IF (COlifp(ix) > 0) COlind(ix) = PAd(COlifp(ix) + IVl1)
   END DO

   !     find the state of the reach or reservoir at the end of
   !     the time interval and the outflows during the interval

   IF (HYdrfg == 1) THEN
      IF (NOdfv > 0) THEN
         !         at least one outflow demand depends on volume
         !         thus, hydraulic routing is required
         CALL route(DAyfg, VConfg, NExits, MXEXIT, COnvfm, DElts, KS, COks, OS, ROs, volt, NRows, &
               & NCols, RChtab, VZerpt, FActa1, FUnct, MOn, NXtmon, DAy, NDays, ODfvfg, ODgtfg, &
               & COlind, OUtdgt, COtdgt, RChno, MEssu, MSgfl, sclu, DAtim, MXCAT, NCats, &
               & MXCUSR, NCogt, COgtc, COgte, CFvol, CFvolc, CFvolp, CFvolf, IRexit, irrdem, &
               & cirrwd, corels, cvolt, cfrac, COnvf, ROwpt, HYecnt, HYwcnt, VOl, O, RO, OVol, &
               & ROvol, COrel, CVol, CO, CRo, COvol, CRovol)
      ELSE
         !         no outflow demands depend on vol
         CALL norout(volt, KS, COks, OS, ROs, DElts, NExits, MXEXIT, ODgtfg, OUtdgt, COtdgt, &
               & VZerpt, AUx1fg, NRows, NCols, RChtab, RChno, MEssu, MSgfl, sclu, DAtim, &
               & NCats, NCogt, COgtc, COgte, IRexit, irrdem, cirrwd, corels, cvolt, cfrac, &
               & ROwpt, HYwcnt, VOl, O, RO, OVol, ROvol, COrel, CVol, CO, CRo, COvol, CRovol)
      END IF
   ELSE IF (HYdrfg == 2) THEN
      !       use new dynamic wave routing algorithm

      DO j = 1, NNode
         !         set input volume to each node
         i = int(NLocin(j))
         IVoldw(j) = 0.0
         IF (i > 0 .AND. i <= NNode) THEN
            IF (IDwfp(i) > 0) IVoldw(j) = PAd(IDwfp(i) + IVl1)
         END IF
         !         if (i.gt.0) then
         !            write(messu,*) 'pad contains ',PAD(IDWFP(I))
         !            write(messu,*) 'pad contains ',PAD(IDWFP(I)+ IVL1)
         !            write(messu,*) 'pad contains ',PAD(IDWFP(I)+ IVL1 +1)
         !          end if
         !          write(messu,*) 'DWROUT:j,ivoldw ',j,ivoldw(j),idwfp(j)
         !          write(messu,*) 'DWROUT: node,previn,invol,idwfp,nlocin ',
         !     1                   j,previn(j),invol(j),IDWFP(J),int(NLOCIN(j))

         !         set input concentration to each node
         i = int(NDwqin(j))
         IDwwq(j) = 0.0
         IF (i > 0 .AND. i <= NNode) THEN
            IF (IDwqfp(i) > 0) IDwwq(j) = PAd(IDwqfp(i) + IVl1)
         END IF
      END DO

      !        write(messu,*) 'B4 DWROUT: PREVIN',PREVIN,IDWFP,IVL1
      !        write(messu,*) 'B4 DWROUT: NDINIT',NDINIT
      CALL dwrout(DElts, UUnits, NNode, NCond, DTs, DWunit, OS(1), ROs, volt, IVoldw, IDwwq, MOn, &
            & NXtmon, DAy, NDays, RChno, MEssu, MSgfl, sclu, DAtim, NOdex, CNode1, CNode2, &
            & CShape, NElev, NDmax, NDsurc, NPonda, NLocin, NDwqin, CLenth, CMann, COff1, &
            & COff2, CGeom1, CGeom2, CGeom3, CGeom4, NWeir, WNode1, WNode2, WType, WOff, WCd, &
            & WFlap, WEc, WCd2, WShape, WGeom1, WGeom2, WGeom3, WGeom4, NOrif, ONode1, ONode2, &
            & OType, OOff, OCd, OFlap, ORat, OShape, OGeom1, OGeom2, OGeom3, OGeom4, DWwqfg, &
            & DWwqnm, DWwqun, DWdeca, HYecnt, HYwcnt, NDinit, CQ0, DWhead, PRevin, PRevi2, &
            & PRevwq, PRevw2, NQin, CQic, VOl, O(1), RO, OVol(1), ROvol, ROdwwq)
      IF (DWwqfg > 0) THEN
         !          write(messu,*) 'AF DWROUT: RODWWQ',RODWWQ
      END IF
      !       only uses the first exit, ignore the rest
      O(2) = 0.0
      O(3) = 0.0
      O(4) = 0.0
      O(5) = 0.0
      OVol(2) = 0.0
      OVol(3) = 0.0
      OVol(4) = 0.0
      OVol(5) = 0.0
   END IF

   IF (NCats >= 1) THEN
      !       do category checks

      !       check for roundoff error
      ckvol = 0.0
      DO ic = 1, NCats
         !thj @    IF (CVOL(IC) .LT. 0.0) CVOL(IC)= 0.0
         ckvol = ckvol + CVol(ic)
      END DO
      IF (ckvol/=VOl) THEN
         !         correct for roundoff error
         IF (ckvol > 0.0) THEN
            !           compute correction factor
            ccorr = VOl / ckvol
            IF ((ccorr > 0.0) .AND. (abs(ccorr - 1.0) > 0.001) .AND. (VOl > 0.01)) THEN
               !             error - category error too high
               CALL omstd(DAtim)
               CALL omsti(RChno)
               rtmp = REAL(VOl, KIND=KIND(rtmp))
               CALL omstr(rtmp)
               rtmp = REAL(ckvol, KIND=KIND(rtmp))
               CALL omstr(rtmp)
               rtmp = REAL(ccorr, KIND=KIND(rtmp))
               CALL omstr(rtmp)
               sgrp = 7
               CALL omsg(MEssu, MSgfl, sclu, sgrp, HYecnt(3))
            END IF

            DO ic = 1, NCats
               CVol(ic) = CVol(ic) * ccorr
            END DO
         ELSE
            !           error - cannot correct
            CALL omstd(DAtim)
            CALL omsti(RChno)
            rtmp = REAL(VOl, KIND=KIND(rtmp))
            CALL omstr(rtmp)
            rtmp = REAL(ckvol, KIND=KIND(rtmp))
            CALL omstr(rtmp)
            sgrp = 8
            CALL omsg(MEssu, MSgfl, sclu, sgrp, HYecnt(6))
            CVol(1) = VOl
         END IF
      END IF

      !       check for demand deficits
      DO ix = 1, NExits
         fg = abs(ODgtfg(ix))
         IF (fg > 0) THEN
            !           check for deficits from this exit
            DO ic = 1, NCats
               IF (COdgtx(fg, ic) > 0) THEN
                  !               see if current demand was met
                  demvol = (cotdgs(fg, ic) * KS + COtdgt(fg, ic) * COks) * DElts
                  !                 there was a deficit
                  IF (demvol > COvol(ix, ic)) CDfvol(ix, ic) = CDfvol(ix, ic) + demvol - &
                        & COvol(ix, ic)
               END IF
            END DO
         END IF
      END DO
   END IF

   IF (AUx1fg >= 1) THEN
      !       compute depth, surface area, average depth and topwidth
      !       get vol in single precision
      rowadd = (ROwpt - 1) * NCols + 1
      CALL auxil(HYdrfg, NCols, RChtab, rowadd, VOl, STcor, LEn, RChno, MEssu, MSgfl, DAtim, sclu, &
            & AUx1fg, HYecnt, DEp, STage, SArea, AVdep, TWid, HRad)

      IF (AUx2fg == 1) THEN
         !         calc av velocity and cross section
         IF (VOl > 0.0) THEN
            IF (NExits == 1) THEN
               lrovel = RO
            ELSE
               lrovel = 0.0
               DO ix = 1, NExits
                  !               check for exits that should be included in avvel calc
                  fg = ODgtfg(ix)
                  !                 include if zero or higher (exclude if negative)
                  !                   fix for case like a water supply withdrawal taking almost
                  ! all water
                  IF (fg > -0.1) lrovel = lrovel + O(ix)
               END DO
            END IF
            !           av velocity
            AVvel = REAL(LEn * lrovel / VOl, KIND=KIND(AVvel))
            !           av cross section
            AVsect = REAL(VOl / LEn, KIND=KIND(AVsect))
         ELSE
            !           no water, no velocity or av cross section
            AVvel = 0.0
            AVsect = 0.0
         END IF

         !           calculate bed shear stress and shear velocity
         IF (AUx3fg == 1) CALL shear(LKfg, AVdep, AVvel, HRad, DB50, AKappa, GAm, GRav, SLope, &
               & UStar, TAu)
      END IF
   END IF

END SUBROUTINE hydr


SUBROUTINE demand(Ncols, Tabrow, Nexits, Odfvfg, Odgtfg, Convf, Colind, Outdgt, Funct, Mxcat, &
      & Ncats, Maxex, Corel, Volt, Delts, Od, Rod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXEXI.INC'

   !  + + + PURPOSE + + +
   !     Find OD(*),ROD which apply at a specified row in RCHTAB.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncols
   REAL, INTENT(IN), DIMENSION(Ncols) :: Tabrow
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odfvfg
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odgtfg
   REAL, INTENT(IN) :: Convf
   REAL, INTENT(IN), DIMENSION(Nexits) :: Colind
   REAL, INTENT(IN), DIMENSION(Nexits) :: Outdgt
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Funct
   INTEGER, INTENT(IN) :: Mxcat
   INTEGER, INTENT(IN) :: Ncats
   INTEGER, INTENT(IN) :: Maxex
   REAL, INTENT(IN), DIMENSION(Maxex, Mxcat) :: Corel
   REAL(KIND=REAL64), INTENT(IN) :: Volt
   REAL, INTENT(IN) :: Delts
   REAL, INTENT(INOUT), DIMENSION(Nexits) :: Od
   REAL, INTENT(INOUT) :: Rod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NCOLS  - number of columns in ftable
   !     TABROW - current ftable rows values
   !     NEXITS - number of exits from the operation
   !     ODFVFG - flag indicating outflow as function of volume for each exit
   !     ODGTFG - flag indicating outflow as function of time for each exit
   !     CONVF  - f(vol) adjustment factor
   !     COLIND - column containing outflow demand (may require interp between 2)
   !     OUTDGT - current time varing outflow demand amount
   !     FUNCT  - user-specified function for combining outflow demand components
   !     MXCAT  - max number of categories
   !     NCATS  - number of categories active
   !     MAXEX  - maximum number of exits
   !     COREL  - current time-varying outflow demand amount for each category
   !              adjusted for category shortage
   !     VOLT   - volume in the reach after inflow, precip and evap
   !     DELTS  - simulation interval in seconds
   !     OD     - rate of demanded outflow for end of interval by exit
   !     ROD    - total rate of demanded outflow for end of interval

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: col1, col2, fg1, fg2, ic, ix
   REAL :: od1, od2, rcol, rcol1, rtmp
   REAL, DIMENSION(MXEXIT) :: odfv, odgt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Rod = 0.0

   !     get function of volume or irrigation demand
   DO ix = 1, Nexits
      fg1 = Odfvfg(ix)
      IF (fg1/=0) THEN
         !         outflow demand n has a f(vol) component
         IF (fg1 > 0) THEN
            !           flag-ptr points directly to col containing f(vol) in rchtab
            odfv(ix) = Tabrow(fg1) * Convf
         ELSE
            !           i is element of array colind(*) which indicates the col
            !           nos containing f(vol) in rchtab for this outflow demand
            !           find the columns to use
            fg1 = abs(fg1)
            rcol = Colind(fg1)
            col1 = ifix(rcol)
            col2 = col1 + 1
            rcol1 = col1

            IF ((abs(rcol - rcol1)) >= 1.0E-6) THEN
               !             interpolate between two adjacent columns in rchtab
               od1 = Tabrow(col1)
               od2 = Tabrow(col2)
               odfv(ix) = (od1 + (rcol - rcol1) * (od2 - od1)) * Convf
            ELSE
               !             use the value in a single column
               odfv(ix) = Tabrow(col1) * Convf
            END IF
         END IF
      END IF
   END DO

   !     get function of time demand
   DO ix = 1, Nexits
      fg2 = abs(Odgtfg(ix))
      IF (fg2 < 1) THEN
         !         no g(t) component
         odgt(ix) = 0.0
         !         outflow demand also has a g(t) component
      ELSE IF (Ncats <= 0) THEN
         !           no categories
         odgt(ix) = Outdgt(fg2)
      ELSE
         !           categories
         odgt(ix) = 0.0
         DO ic = 1, Ncats
            odgt(ix) = odgt(ix) + Corel(fg2, ic)
         END DO
      END IF
   END DO

   !     combine the two outflow demand components using the
   !     user-specified function
   !     casentry funct(n)
   DO ix = 1, Nexits
      Od(ix) = 0.0
      IF (Odfvfg(ix)/=0) THEN
         !         there is a function of colume demand
         IF (abs(Odgtfg(ix)) <= 0) THEN
            !           there is no function of time demand
            Od(ix) = odfv(ix)
            !           combine - start case
         ELSE IF (Funct(ix) == 2) THEN
            !             case max
            Od(ix) = max(odfv(ix), odgt(ix))
         ELSE IF (Funct(ix) == 4) THEN
            !             case max with special reservoir operation.
            !             In this case, odgt is a time series of target volumes
            !             instead of outflow rate.

            !             The total outflow demand is computed as the maximum of
            !              1) the volume-dependent demand (min flow for example) and
            !              2) the difference between the actual volume and
            !                 the target volume.

            rtmp = REAL((Volt - odgt(ix)) / Delts, KIND=KIND(rtmp))
            Od(ix) = max(odfv(ix), rtmp)
         ELSE IF (Funct(ix) == 3) THEN
            !             case sum
            Od(ix) = odfv(ix) + odgt(ix)
         ELSE
            !             case min
            Od(ix) = min(odfv(ix), odgt(ix))
         END IF
      ELSE IF (abs(Odgtfg(ix)) > 0) THEN
         !         there is function of time demand
         Od(ix) = odgt(ix)
      ELSE
         !         there are no demands
         Od(ix) = 0.0
      END IF
      !       find total outflow demand
      Rod = Rod + Od(ix)
   END DO

END SUBROUTINE demand


SUBROUTINE catadj(Nexits, Mxcats, Ncats, Maxex, Cotdgt, Ks, Coks, Delts, Fvfg, Cvolt, Cfrac, &
      & Mxusrc, Cfvol, Cfvolc, Cfvolp, Cfvolf, Ncogt, Cogtc, Cogte, Odgtfg, Corels, &
      & Oseff, Roseff, Corel)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXEXI.INC'
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     Adjust category demand time series when current category storage
   !     is not sufficient.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN) :: Mxcats
   INTEGER, INTENT(IN) :: Ncats
   INTEGER, INTENT(IN) :: Maxex
   REAL, INTENT(IN), DIMENSION(Maxex, Mxcats) :: Cotdgt
   REAL, INTENT(IN) :: Ks
   REAL, INTENT(IN) :: Coks
   REAL, INTENT(IN) :: Delts
   INTEGER, INTENT(IN) :: Fvfg
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Mxcats) :: Cvolt
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Mxcats) :: Cfrac
   INTEGER, INTENT(IN) :: Mxusrc
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Cfvol
   INTEGER, INTENT(IN), DIMENSION(Mxusrc, Nexits) :: Cfvolc
   INTEGER, INTENT(IN), DIMENSION(Mxusrc, Nexits) :: Cfvolp
   REAL, INTENT(IN), DIMENSION(Mxusrc, Nexits) :: Cfvolf
   INTEGER, INTENT(IN) :: Ncogt
   INTEGER, INTENT(IN), DIMENSION(Mxusrc) :: Cogtc
   INTEGER, INTENT(IN), DIMENSION(Mxusrc) :: Cogte
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odgtfg
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcats) :: Corels
   REAL, INTENT(INOUT), DIMENSION(Nexits) :: Oseff
   REAL, INTENT(INOUT) :: Roseff
   REAL, INTENT(OUT), DIMENSION(Maxex, Mxcats) :: Corel

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NEXITS - number of exits from the operation
   !     MXCATS - max number of categories
   !     NCATS  - number of categories active
   !     MAXEX  - maximum number of exits
   !     COTDGT - value of category demand time series at end of interval
   !     KS     - weighting factor
   !     COKS   - complement of KS (1-KS)
   !     DELTS  - simulation interval in seconds
   !     FVFG   - flag indicating whether f(vol) demands are being considered
   !     CVOLT  - volume in each category after inflow, precip, and evap
   !     CFRAC  - fraction of total volume belonging to each category
   !     MXUSRC - maximum number of user-specified category allocations
   !     CFVOL  - if positive, the primary category for fvol demands from each
   !              exit; if negative, the number of categories specifed for such
   !              demands
   !     CFVOLC - category of an fvol allocation
   !     CFVOLP - priority of an fvol allocation
   !     CFVOLF - fraction of an fvol allocation
   !     NCOGT  - number of category demands
   !     COGTC  - category of a category demand
   !     COGTE  - exit of a category demand
   !     ODGTFG - flag indicating outflow as function of time for each exit
   !     CORELS - time-varying outflow demand amount for each category
   !              at beginning of interval - input: original; output: effective
   !     OSEFF  - effective starting flow rate from each exit
   !     ROSEFF - total effective starting flow rate
   !     COREL  - current time-varying outflow demand amount for each category
   !              adjusted for category shortage

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   REAL :: coint, coksf, cshort, fovol, ksf
   REAL(KIND=REAL64), DIMENSION(MXCAT) :: cvint
   REAL, DIMENSION(MXCAT) :: fcov
   INTEGER :: fg, ic, ig, ix, n
   REAL, DIMENSION(MXEXIT) :: fos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA r0/0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL catfrc, copyd, copyr, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     vol intercept begins as starting volume
   CALL copyd(Ncats, Cvolt, cvint)
   n = MXEXIT * Ncats
   CALL zipr(n, r0, Corel)

   !     calculate factors for ks and coks
   ksf = Ks * Delts
   coksf = Coks * Delts

   IF (Ks > 0.0) THEN
      !       check ks term

      IF (Fvfg >= 1) THEN
         !       check ks term of fvol water

         CALL copyr(Nexits, Oseff, fos)

         !         subtract off category demands to determine fvol ks water
         DO ig = 1, Ncogt
            ic = Cogtc(ig)
            ix = Cogte(ig)
            fg = abs(Odgtfg(ix))
            fos(ix) = fos(ix) - Corels(fg, ic)
            !             prevent underflow
            IF (abs(fos(ix)) < Oseff(ix) * 1.0E-5) fos(ix) = 0.0
         END DO

         !         allocate fvol water and reduce volume intercept
         DO ix = 1, Nexits
            fovol = fos(ix) * Ks * Delts
            CALL catfrc(fovol, Ncats, Cfvol(ix), Mxusrc, Cfvolc(1, ix), Cfvolp(1, ix), Cfvolf(1, ix&
                  ), &
                  & cvint, Cfrac, fcov)
         END DO
      END IF

      !       now check gt water
      DO ig = 1, Ncogt
         ic = Cogtc(ig)
         ix = Cogte(ig)
         fg = abs(Odgtfg(ix))

         !         determine maximum ks demand rate
         coint = REAL(cvint(ic) / ksf, KIND=KIND(coint))

         IF (coint < Corels(fg, ic)) THEN
            !           reduce effective starting flow rates
            cshort = Corels(fg, ic) - coint
            Oseff(ix) = Oseff(ix) - cshort
            Roseff = Roseff - cshort

            !           reset volume intercept and reduce ks demand
            Corels(fg, ic) = coint
            cvint(ic) = 0.0
         ELSE
            !           reduce volume intercept
            cvint(ic) = cvint(ic) - dble(Corels(fg, ic) * ksf)
            !             prevent underflow
            IF (abs(cvint(ic)) < Cvolt(ic) * 1.0E-5) cvint(ic) = 0.0
         END IF
      END DO
   END IF

   !     loop through demands from highest to lowest priority to satisfy
   !     as many as possible
   DO ig = 1, Ncogt
      ic = Cogtc(ig)
      ix = Cogte(ig)
      fg = abs(Odgtfg(ix))

      !       determine maximum coks rate
      coint = REAL(cvint(ic) / coksf, KIND=KIND(coint))
      IF (coint <= Cotdgt(fg, ic)) THEN
         !         not enough water for coks demand
         cvint(ic) = 0.0
         Corel(fg, ic) = coint
      ELSE
         !         enough water for coks demand
         cvint(ic) = cvint(ic) - dble(Cotdgt(fg, ic) * coksf)
         !           prevent underflow
         IF (abs(cvint(ic)) < Cvolt(ic) * 1.0E-5) cvint(ic) = 0.0
         Corel(fg, ic) = Cotdgt(fg, ic)
      END IF

   END DO

END SUBROUTINE catadj


SUBROUTINE catall(Nexits, Maxex, Oseff, O, Ks, Coks, Delts, Mxcats, Ncats, Cvolt, Corels, Corel, &
      & Fvfg, Cfvol, Mxusrc, Cfvolc, Cfvolp, Cfvolf, Odgtfg, Ncogt, Cogtc, Cogte, Funct, &
      & Irexit, Cfrac, Cvol, Co, Cro, Covol, Crovol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXEXI.INC'
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     Allocate final storages, outflow rates, and outflow volumes to
   !     categories.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN) :: Maxex
   REAL, INTENT(IN), DIMENSION(Nexits) :: Oseff
   REAL, INTENT(IN), DIMENSION(Nexits) :: O
   REAL, INTENT(IN) :: Ks
   REAL, INTENT(IN) :: Coks
   REAL, INTENT(IN) :: Delts
   INTEGER, INTENT(IN) :: Mxcats
   INTEGER, INTENT(IN) :: Ncats
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Mxcats) :: Cvolt
   REAL, INTENT(IN), DIMENSION(Maxex, Mxcats) :: Corels
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcats) :: Corel
   INTEGER, INTENT(IN) :: Fvfg
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Cfvol
   INTEGER, INTENT(IN) :: Mxusrc
   INTEGER, INTENT(IN), DIMENSION(Mxusrc, Nexits) :: Cfvolc
   INTEGER, INTENT(IN), DIMENSION(Mxusrc, Nexits) :: Cfvolp
   REAL, INTENT(IN), DIMENSION(Mxusrc, Nexits) :: Cfvolf
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odgtfg
   INTEGER, INTENT(IN) :: Ncogt
   INTEGER, INTENT(IN), DIMENSION(Mxusrc) :: Cogtc
   INTEGER, INTENT(IN), DIMENSION(Mxusrc) :: Cogte
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Funct
   INTEGER, INTENT(IN) :: Irexit
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Mxcats) :: Cfrac
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Mxcats) :: Cvol
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcats) :: Co
   REAL, INTENT(INOUT), DIMENSION(Mxcats) :: Cro
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcats) :: Covol
   REAL, INTENT(INOUT), DIMENSION(Mxcats) :: Crovol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NEXITS - number of exits from the operation
   !     MAXEX  - maximum number of exits
   !     OSEFF  - effective starting flow rate from each exit
   !     O      - rate of outflow from each reach exit at end of interval
   !     KS     - weighting factor
   !     COKS   - complement of KS (1-KS)
   !     DELTS  - simulation interval in seconds
   !     MXCATS - max number of categories
   !     NCATS  - number of categories active
   !     CVOLT  - volume in each category after inflow, precip, and evap
   !     CORELS - time-varying outflow demand amount for each category
   !              at beginning of interval - input: original; output: effective
   !     COREL  - current time-varying outflow demand amount for each category
   !              adjusted for category shortage
   !     FVFG   - flag indicating whether there is fvol water to allocate
   !     CFVOL  - if positive, the primary category for fvol demands from each
   !              exit; if negative, the number of categories specifed for such
   !              demands
   !     MXUSRC - maximum number of user-specified category allocations
   !     CFVOLC - category of an fvol allocation
   !     CFVOLP - priority of an fvol allocation
   !     CFVOLF - fraction of an fvol allocation
   !     ODGTFG - flag indicating outflow as function of time for each exit
   !     NCOGT  - number of category demands
   !     COGTC  - category of a category demand
   !     COGTE  - exit of a category demand
   !     FUNCT  - user-specified function for combining outflow demand components
   !     IREXIT - exit number for irrigation withdrawals
   !     CFRAC  - fraction of total volume belonging to each category
   !     CVOL   - volume of water in category above bed
   !     CO     - rate of outflow from each category exit at end of interval
   !     CRO    - total rate of outflow from category at end of interval
   !     COVOL  - volume of water leaving category in an interval by exit
   !     CROVOL - total volume of water leaving category in an interval

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   REAL :: fco, fovol
   REAL, DIMENSION(MXCAT) :: fcovck, fcovks
   INTEGER :: fg, ic, ig, ix, n
   REAL, DIMENSION(MXEXIT) :: fo, fos
   REAL(KIND=REAL64) :: lvol

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA r0/0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL catfrc, copyd, copyr, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     reset category variables
   n = Maxex * Ncats
   CALL zipr(n, r0, Covol)
   CALL zipr(n, r0, Co)
   CALL zipr(Ncats, r0, Crovol)
   CALL zipr(Ncats, r0, Cro)
   CALL copyd(Ncats, Cvolt, Cvol)

   !     initialize fvol rates
   CALL copyr(Nexits, Oseff, fos)
   CALL copyr(Nexits, O, fo)

   !     allocate gt water and get fvol rates
   DO ig = 1, Ncogt
      ic = Cogtc(ig)
      ix = Cogte(ig)
      fg = abs(Odgtfg(ix))

      !       subtract all demands from appropriate category in priority order

      fos(ix) = fos(ix) - Corels(fg, ic)
      !         prevent underflow
      IF (fos(ix) < 0.0) fos(ix) = 0.0
      IF ((Funct(ix) == 1) .AND. (fo(ix) < Corel(fg, ic))) THEN
         !         outflow was reduced for this exit due to min(f,g)
         Corel(fg, ic) = fo(ix)
         fo(ix) = 0.0
      ELSE
         !         outflow was not reduced
         fo(ix) = fo(ix) - Corel(fg, ic)
      END IF
      !         prevent underflow
      IF (fo(ix) < 0.0) fo(ix) = 0.0
      Co(ix, ic) = Co(ix, ic) + Corel(fg, ic)
      Cro(ic) = Cro(ic) + Corel(fg, ic)
      Covol(ix, ic) = (Corels(fg, ic) * Ks + Corel(fg, ic) * Coks) * Delts
      Crovol(ic) = Crovol(ic) + Covol(ix, ic)
      Cvol(ic) = Cvol(ic) - dble(Covol(ix, ic))
      !         prevent underflow
      IF (Cvol(ic) < 0.0) Cvol(ic) = 0.0
   END DO

   IF (Ncogt >= 1) THEN
      !       volume fractions have changed

      !       get total available
      lvol = 0.0
      DO ic = 1, Ncats
         lvol = lvol + Cvol(ic)
      END DO
      DO ic = 1, Ncats
         IF (lvol > 0.0) THEN
            !           compute fraction
            Cfrac(ic) = Cvol(ic) / lvol
         ELSE
            !           reset fraction
            Cfrac(ic) = 1.0 / Ncats
         END IF
      END DO
   END IF

   IF (Fvfg > 0) THEN
      !       now allocate fvol water
      DO ix = 1, Nexits

         IF (ix/=Irexit) THEN
            !           allocate ks water
            fovol = fos(ix) * Ks * Delts
            IF (fovol > 0.0) THEN
               !             there is water to allocate
               CALL catfrc(fovol, Ncats, Cfvol(ix), Mxusrc, Cfvolc(1, ix), Cfvolp(1, ix), &
                     & Cfvolf(1, ix), Cvol, Cfrac, fcovks)
            ELSE
               !             no water
               CALL zipr(Ncats, r0, fcovks)
            END IF

            !           allocate coks water
            fovol = fo(ix) * Coks * Delts
            IF (fovol > 0.0) THEN
               !             there is water to allocate
               CALL catfrc(fovol, Ncats, Cfvol(ix), Mxusrc, Cfvolc(1, ix), Cfvolp(1, ix), &
                     & Cfvolf(1, ix), Cvol, Cfrac, fcovck)
            ELSE
               !             no water
               CALL zipr(Ncats, r0, fcovck)
            END IF
            DO ic = 1, Ncats
               !             add this outflow
               fco = fcovck(ic) / (Coks * Delts)
               Co(ix, ic) = Co(ix, ic) + fco
               Cro(ic) = Cro(ic) + fco
               Covol(ix, ic) = Covol(ix, ic) + fcovks(ic) + fcovck(ic)
               Crovol(ic) = Crovol(ic) + fcovks(ic) + fcovck(ic)
            END DO
         END IF
      END DO
   END IF

END SUBROUTINE catall


SUBROUTINE fndrow(Nrows, Ncols, Rchtab, Vol, Rchno, Messu, Msgfl, Sclu, Datim, Rowpt, Hywcnt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Search RCHTAB, starting at the row indicated by ROWPT, until
   !     we reach the row which is the lower boundary of the interval
   !     containing VOL. ROWPT is updated to point to this row.
   !     If finding VOL requires extrapolation of the RCHTAB, we keep in
   !     the last interval of the table, with ROWPT pointing to
   !     Nrows-1.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Ncols
   REAL, INTENT(IN), DIMENSION(1000) :: Rchtab
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(INOUT) :: Rowpt
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Hywcnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NROWS  - number of rows in ftable
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     VOL    - volume of water in reach above bed
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing error and warning message details
   !     DATIM  - date and time of day
   !     ROWPT  - starting row to search in ftable, updated for next time
   !     HYWCNT - count of warning messages for section HYDR

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: move, rowad1, rowad2, sgrp
   REAL :: v1, v2, volsp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   volsp = REAL(Vol, KIND=KIND(volsp))
   Loop_1_1: DO

      !     dountil MOVE=0
      rowad1 = (Rowpt - 1) * Ncols + 1
      v1 = Rchtab(rowad1 + 2)
      rowad2 = rowad1 + Ncols
      v2 = Rchtab(rowad2 + 2)

      !       check whether VOL is between V1 and V2. if not, indicate which
      !       way to move in RCHTAB. if VOL requires extrapolation of the
      !       table, give a warning and indicate to stay in the last interval
      IF (volsp > v2) THEN
         !         move up a row
         move = 1
         Rowpt = Rowpt + 1
         !         check for extrapolation
         IF (Rowpt == Nrows) THEN
            !           warn that extrapolation of rchtab will take place
            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omsti(Nrows)
            CALL omstr(v1)
            CALL omstr(v2)
            CALL omstr(volsp)
            sgrp = 6
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Hywcnt(1))
            !           back to top row
            Rowpt = Rowpt - 1
            !           no more movement
            move = 0
         END IF
      ELSE IF (volsp < v1) THEN
         !         move down a row
         move = -1
         Rowpt = Rowpt - 1
      ELSE
         !         got to correct spot
         move = 0
      END IF
      IF (move == 0) EXIT Loop_1_1
   END DO Loop_1_1
   !     end dountil

END SUBROUTINE fndrow


SUBROUTINE norout(Volt, Ks, Coks, Os, Ros, Delts, Nexits, Maxex, Odgtfg, Outdgt, Cotdgt, Vzerpt, &
      & Aux1fg, Nrows, Ncols, Rchtab, Rchno, Messu, Msgfl, Sclu, Datim, Ncats, Ncogt, &
      & Cogtc, Cogte, Irexit, Irrdem, Cirrwd, Corels, Cvolt, Cfrac, Rowpt, Hywcnt, Vol, &
      & O, Ro, Ovol, Rovol, Corel, Cvol, Co, Cro, Covol, Crovol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXEXI.INC'
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     Find the state of the reach or reservoir at the end of
   !     the time interval and the outflows from it.

   !     This algorithm is used where none of the outflow demands
   !     depend on VOL.  Hence, hydraulic routing is not required.

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Volt
   REAL, INTENT(IN) :: Ks
   REAL, INTENT(IN) :: Coks
   REAL, INTENT(IN) :: Os
   REAL, INTENT(IN) :: Ros
   REAL, INTENT(IN) :: Delts
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN) :: Maxex
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odgtfg
   REAL, INTENT(IN), DIMENSION(Nexits) :: Outdgt
   REAL, INTENT(IN) :: Cotdgt
   INTEGER, INTENT(IN) :: Vzerpt
   INTEGER, INTENT(IN) :: Aux1fg
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Ncols
   REAL, INTENT(IN), DIMENSION(1000) :: Rchtab
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Ncats
   INTEGER, INTENT(IN) :: Ncogt
   INTEGER, INTENT(IN), DIMENSION(Ncogt) :: Cogtc
   INTEGER, INTENT(IN), DIMENSION(Ncogt) :: Cogte
   INTEGER, INTENT(IN) :: Irexit
   REAL, INTENT(IN) :: Irrdem
   REAL, INTENT(IN), DIMENSION(Ncats) :: Cirrwd
   REAL, INTENT(INOUT), DIMENSION(Maxex, Ncats) :: Corels
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Ncats) :: Cvolt
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Ncats) :: Cfrac
   INTEGER, INTENT(INOUT) :: Rowpt
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Hywcnt
   REAL(KIND=REAL64), INTENT(INOUT) :: Vol
   REAL, INTENT(INOUT), DIMENSION(Nexits) :: O
   REAL, INTENT(INOUT) :: Ro
   REAL, INTENT(OUT), DIMENSION(Nexits) :: Ovol
   REAL, INTENT(INOUT) :: Rovol
   REAL, INTENT(INOUT), DIMENSION(Maxex, Ncats) :: Corel
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Ncats) :: Cvol
   REAL, INTENT(INOUT), DIMENSION(Maxex, Ncats) :: Co
   REAL, INTENT(INOUT), DIMENSION(Ncats) :: Cro
   REAL, INTENT(INOUT), DIMENSION(Maxex, Ncats) :: Covol
   REAL, INTENT(INOUT), DIMENSION(Ncats) :: Crovol
   DIMENSION Os(Nexits), Cotdgt(Maxex, Ncats)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOLT   - volume in the reach after inflow, precip and evap
   !     KS     - weighting factor
   !     COKS   - complement of KS (1-KS)
   !     OS     - rate of outflow from each exit of reach at start of interval
   !     ROS    - total rate of outflow from reach at start of interval
   !     DELTS  - simulation interval in seconds
   !     NEXITS - number of exits from the operation
   !     MAXEX  - maximum number of exits
   !     ODGTFG - flag indicating outflow as function of time for each exit
   !     OUTDGT - current time varing outflow demand amount
   !     COTDGT - value of category demand time series at end of interval
   !     VZERPT - pointer to highest row with zero volume
   !     AUX1FG - auxiliary calculation flag - 0: no calculation
   !                                 1: calc DEP,STAGE,AVDEP,TWID,HRAD,SAREA
   !                                    if VOL > 0
   !                                 2: calc same even if VOL = 0
   !     NROWS  - number of rows in ftable
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing error and warning message details
   !     DATIM  - date and time of day
   !     NCATS  - number of categories active
   !     NCOGT  - number of category demands
   !     COGTC  - category of a category demand
   !     COGTE  - exit of a category demand
   !     IREXIT - exit number for irrigation demand
   !     IRRDEM - rate of irrigation demand
   !     CIRRWD - irrigation withdrawal from each category
   !     CORELS - time-varying outflow demand amount for each category
   !              at beginning of interval - input: original; output: effective
   !     CVOLT  - volume in each category after inflow, precip, and evap
   !     CFRAC  - fraction of total volume belonging to each category
   !     ROWPT  - starting row to search in ftable, updated for next time
   !     HYWCNT - count of warning messages for section HYDR
   !     VOL    - volume of water in reach above bed
   !     O      - rate of outflow from each reach exit at end of interval
   !     RO     - total rate of outflow from reach at end of interval
   !     OVOL   - volume of water leaving reach in an interval by exit
   !     ROVOL  - total volume of water leaving reach in an interval
   !     COREL  - current time-varying outflow demand amount for each category
   !              adjusted for category shortage
   !     CVOL   - volume of water in category above bed
   !     CO     - rate of outflow from each category exit at end of interval
   !     CRO    - total rate of outflow from category at end of interval
   !     COVOL  - volume of water leaving category in an interval by exit
   !     CROVOL - total volume of water leaving category in an interval

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0
   INTEGER, DIMENSION(5), SAVE :: ifive
   REAL, SAVE :: r0, r1
   REAL, DIMENSION(5), SAVE :: rfive

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(MXCUSR) :: cdumi
   REAL, DIMENSION(MXCUSR) :: cdumr
   REAL :: cirrdm, ointsp, rod, roseff, tro
   INTEGER :: ic, ix
   REAL, DIMENSION(MXEXIT) :: od, oseff
   REAL(KIND=REAL64) :: oint, volint

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, ifive/0, 0, 0, 0, 0, 0/
   DATA r0, r1, rfive/0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL catadj, catall, copyr, demand, fndrow, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   roseff = Ros
   CALL copyr(Nexits, Os, oseff)
   !       categories - see if any categories run out
   IF (Ncats >= 1) CALL catadj(Nexits, MXCAT, Ncats, Maxex, Cotdgt, Ks, Coks, Delts, i0, Cvolt, &
         & Cfrac, MXCUSR, cdumi, cdumi, cdumi, cdumr, Ncogt, Cogtc, Cogte, &
         & Odgtfg, Corels, oseff, roseff, Corel)

   !     find intercept of EQ 4 on VOL axis
   volint = Volt - Ks * roseff * Delts
   !       prevent underflow
   IF (abs(volint) < Volt * 1.0E-5) volint = 0.0

   IF (volint <= 0.0) THEN
      !       case 3 -- no solution to simultaneous equations
      !       set state variables to reflect empty condition
      Rowpt = Vzerpt
      Vol = 0.0
      Ro = 0.0
      CALL zipr(Nexits, r0, O)
      Rovol = REAL(Volt, KIND=KIND(Rovol))
      DO ix = 1, Nexits
         IF (roseff > 0.0) THEN
            !           prorate by starting flow rates
            Ovol(ix) = Rovol * oseff(ix) / roseff
         ELSE
            !           divide equally among exits
            Ovol(ix) = Rovol / Nexits
         END IF
      END DO
   ELSE
      !       case 1 or 2
      !       find intercept of eq 4 on the o axis
      oint = volint / (Delts * Coks)
      ointsp = REAL(oint, KIND=KIND(ointsp))

      !       find the outflow demands
      CALL demand(Ncols, Rchtab, Nexits, ifive, Odgtfg, r1, rfive, Outdgt, ifive, MXCAT, Ncats, &
            & MXEXIT, Corel, Volt, Delts, od, rod)

      IF (ointsp >= rod) THEN
         !         case 1 -- outflow demands are met in full
         Ro = rod
         Vol = volint - Coks * Ro * Delts
         !           prevent underflow
         IF (Vol < 1.0E-5) Vol = 0.0
         DO ix = 1, Nexits
            O(ix) = od(ix)
         END DO
      ELSE
         !         case 2 -- outflow demands cannot be met in full
         !         find the actual outflows -- satisfy as many as poss in full
         !         satisfy others partially or not at all

         Rowpt = Vzerpt
         Vol = 0.0
         Ro = 0.0

         DO ix = 1, Nexits
            tro = Ro + od(ix)
            IF (tro <= ointsp) THEN
               !             demand met
               O(ix) = od(ix)
               Ro = tro
            ELSE
               !             demand part met
               O(ix) = ointsp - Ro
               Ro = ointsp
            END IF
         END DO
      END IF

      !         set rchtab row pointer, ready for subroutine auxil
      IF (Aux1fg >= 1) CALL fndrow(Nrows, Ncols, Rchtab, Vol, Rchno, Messu, Msgfl, Sclu, Datim, &
            & Rowpt, Hywcnt)

      IF ((Irexit >= 1) .AND. (Irrdem > 0.0)) THEN
         !         an irrigation demand was made before routing
         oseff(Irexit) = Irrdem
         O(Irexit) = Irrdem
         roseff = roseff + Irrdem
         Ro = Ro + Irrdem
      END IF

      !       estimate the volumes of outflow
      Rovol = (Ks * roseff + Coks * Ro) * Delts
      DO ix = 1, Nexits
         Ovol(ix) = (Ks * oseff(ix) + Coks * O(ix)) * Delts
      END DO
   END IF

   IF (Ncats >= 1) THEN
      !       allocate outflows among categories
      CALL catall(Nexits, MXEXIT, oseff, O, Ks, Coks, Delts, MXCAT, Ncats, Cvolt, Corels, Corel, &
            & i0, cdumi, MXCUSR, cdumi, cdumi, cdumr, Odgtfg, Ncogt, Cogtc, Cogte, ifive, &
            & Irexit, Cfrac, Cvol, Co, Cro, Covol, Crovol)

      IF ((Irexit >= 1) .AND. (Irrdem > 0.0)) THEN
         !         an irrigation demand was made before routing
         DO ic = 1, Ncats
            cirrdm = Cirrwd(ic) / Delts
            Co(Irexit, ic) = cirrdm
            Covol(Irexit, ic) = Cirrwd(ic)
            Cro(ic) = Cro(ic) + cirrdm
            Crovol(ic) = Crovol(ic) + Cirrwd(ic)
         END DO
      END IF
   END IF

END SUBROUTINE norout


SUBROUTINE route(Dayfg, Vconfg, Nexits, Maxex, Convfm, Delts, Ks, Coks, Os, Ros, Volt, Nrows, &
      & Ncols, Rchtab, Vzerpt, Facta1, Funct, Mon, Nxtmon, Day, Ndays, Odfvfg, Odgtfg, &
      & Colind, Outdgt, Cotdgt, Rchno, Messu, Msgfl, Sclu, Datim, Mxcat, Ncats, Mxcusr, &
      & Ncogt, Cogtc, Cogte, Cfvol, Cfvolc, Cfvolp, Cfvolf, Irexit, Irrdem, Cirrwd, &
      & Corels, Cvolt, Cfrac, Convf, Rowpt, Hyecnt, Hywcnt, Vol, O, Ro, Ovol, Rovol, &
      & Corel, Cvol, Co, Cro, Covol, Crovol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXEXI.INC'

   !  + + + PURPOSE + + +
   !     Find the state of the reach or reservoir at the end of
   !     the time interval and the outflows from it, used if one or more
   !     of the outflow demands depend on VOL.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vconfg
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN) :: Maxex
   REAL, INTENT(IN), DIMENSION(12) :: Convfm
   REAL, INTENT(IN) :: Delts
   REAL, INTENT(IN) :: Ks
   REAL, INTENT(IN) :: Coks
   REAL, INTENT(IN), DIMENSION(Nexits) :: Os
   REAL, INTENT(IN) :: Ros
   REAL(KIND=REAL64), INTENT(IN) :: Volt
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Ncols
   REAL, INTENT(IN), DIMENSION(1000) :: Rchtab
   INTEGER, INTENT(IN) :: Vzerpt
   REAL, INTENT(IN) :: Facta1
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Funct
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odfvfg
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odgtfg
   REAL, INTENT(IN), DIMENSION(Nexits) :: Colind
   REAL, INTENT(IN), DIMENSION(Nexits) :: Outdgt
   REAL, INTENT(IN) :: Cotdgt
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Mxcat
   INTEGER, INTENT(IN) :: Ncats
   INTEGER, INTENT(IN) :: Mxcusr
   INTEGER, INTENT(IN) :: Ncogt
   INTEGER, INTENT(IN), DIMENSION(Mxcusr) :: Cogtc
   INTEGER, INTENT(IN), DIMENSION(Mxcusr) :: Cogte
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Cfvol
   INTEGER, INTENT(IN), DIMENSION(Mxcusr, Nexits) :: Cfvolc
   INTEGER, INTENT(IN), DIMENSION(Mxcusr, Nexits) :: Cfvolp
   REAL, INTENT(IN), DIMENSION(Mxcusr, Nexits) :: Cfvolf
   INTEGER, INTENT(IN) :: Irexit
   REAL, INTENT(IN) :: Irrdem
   REAL, INTENT(IN), DIMENSION(Ncats) :: Cirrwd
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcat) :: Corels
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Mxcat) :: Cvolt
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Mxcat) :: Cfrac
   REAL, INTENT(INOUT) :: Convf
   INTEGER, INTENT(INOUT) :: Rowpt
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Hyecnt
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Hywcnt
   REAL(KIND=REAL64), INTENT(INOUT) :: Vol
   REAL, INTENT(INOUT), DIMENSION(Nexits) :: O
   REAL, INTENT(INOUT) :: Ro
   REAL, INTENT(OUT), DIMENSION(Nexits) :: Ovol
   REAL, INTENT(INOUT) :: Rovol
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcat) :: Corel
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Mxcat) :: Cvol
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcat) :: Co
   REAL, INTENT(INOUT), DIMENSION(Mxcat) :: Cro
   REAL, INTENT(INOUT), DIMENSION(Maxex, Mxcat) :: Covol
   REAL, INTENT(INOUT), DIMENSION(Mxcat) :: Crovol
   DIMENSION Cotdgt(Maxex, Mxcat)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VCONFG - flag indicating outflow demand varies by month
   !     NEXITS - number of exits from the operation
   !     MAXEX  - maximum number of exits
   !     CONVFM - monthly f(vol) adjustment factor
   !     DELTS  - simulation interval in seconds
   !     KS     - weighting factor
   !     COKS   - complement of KS (1-KS)
   !     OS     - rate of outflow from each exit of reach at start of interval
   !     ROS    - total rate of outflow from reach at start of interval
   !     VOLT   - volume in the reach after inflow, precip and evap
   !     NROWS  - number of rows in ftable
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     VZERPT - pointer to highest row with zero volume
   !     FACTA1 - term in eq 18 = 1.0/(COKS*DELTS)
   !     FUNCT  - user-specified function for combining outflow demand components
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     ODFVFG - flag indicating outflow as function of volume for each exit
   !     ODGTFG - flag indicating outflow as function of time for each exit
   !     COLIND - column containing outflow demand (may require interp between 2)
   !     OUTDGT - current time varing outflow demand amount
   !     COTDGT - value of category demand time series at end of interval
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing error and warning message details
   !     DATIM  - date and time
   !     MXCAT  - max number of categories
   !     NCATS  - number of categories active
   !     NCOGT  - number of category demands
   !     COGTC  - category of a category demand
   !     COGTE  - exit of a category demand
   !     CFVOL  - if positive, the primary category for fvol demands from each
   !              exit; if negative, the number of categories specifed for such
   !              demands
   !     MXCUSR - maximum number of user-specified category allocations
   !     CFVOLC - category of an fvol allocation
   !     CFVOLP - priority of an fvol allocation
   !     CFVOLF - fraction of an fvol allocation
   !     IREXIT - exit number for irrigation demand
   !     IRRDEM - rate of irrigation demand
   !     CIRRWD - irrigation withdrawal from each category
   !     CORELS - time-varying outflow demand amount for each category
   !              at beginning of interval - input: original; output: effective
   !     CVOLT  - volume in each category after inflow, precip, and evap
   !     CFRAC  - fraction of total volume belonging to each category
   !     CONVF  - f(vol) adjustment factor
   !     ROWPT  - starting row to search in ftable, updated for next time
   !     HYECNT - count of error messages for section HYDR
   !     HYWCNT - count of warning messages for section HYDR
   !     VOL    - volume of water in reach above bed
   !     O      - rate of outflow from each reach exit at end of interval
   !     RO     - total rate of outflow from reach at end of interval
   !     OVOL   - volume of water leaving reach in an interval by exit
   !     ROVOL  - total volume of water leaving reach in an interval
   !     COREL  - current time-varying outflow demand amount for each category
   !              adjusted for category shortage
   !     CVOL   - volume of water in category above bed
   !     CO     - rate of outflow from each category exit at end of interval
   !     CRO    - total rate of outflow from category at end of interval
   !     COVOL  - volume of water leaving category in an interval by exit
   !     CROVOL - total volume of water leaving category in an interval

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   REAL :: cirrdm, ointsp, rodz, roseff, tro
   INTEGER :: ic, ix, rowad
   REAL, DIMENSION(MXEXIT) :: odz, oseff
   REAL(KIND=REAL64) :: oint, volint

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA r0/0.0/
   DATA i1/1/

   !  + + + EXTERNALS + + +
   EXTERNAL catadj, catall, copyr, demand, solve, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       first interval of the day
      IF (Vconfg == 1) THEN
         !         conversion factor for f(vol) discharge components is
         !         allowed to vary monthly throughout the year,
         !         interpolate for the daily value
         Convf = dayval(Convfm(Mon), Convfm(Nxtmon), Day, Ndays)
      ELSE
         !         conversion factor for f(vol) discharge components does not
         !         vary throughout the year
         Convf = 1.0
      END IF
   END IF

   roseff = Ros
   CALL copyr(Nexits, Os, oseff)
   !       categories - see if any categories run out
   IF (Ncats >= 1) CALL catadj(Nexits, Mxcat, Ncats, Maxex, Cotdgt, Ks, Coks, Delts, i1, Cvolt, &
         & Cfrac, Mxcusr, Cfvol, Cfvolc, Cfvolp, Cfvolf, Ncogt, Cogtc, Cogte, &
         & Odgtfg, Corels, oseff, roseff, Corel)

   !     find intercept of EQ 4 on VOL axis
   volint = Volt - Ks * roseff * Delts
   !       prevent underflow
   IF (abs(volint) < Volt * 1.0E-5) volint = 0.0

   IF (volint <= 0.0) THEN
      !       case 3 -- no solution to simultaneous equations
      !       set state variables to reflect empty condition
      Rowpt = Vzerpt
      Vol = 0.0
      Ro = 0.0
      CALL zipr(Nexits, r0, O)
      Rovol = REAL(Volt, KIND=KIND(Rovol))
      DO ix = 1, Nexits
         IF (roseff > 0.0) THEN
            !           prorate by starting flow rates
            Ovol(ix) = Rovol * oseff(ix) / roseff
         ELSE
            !           divide equally among exits
            Ovol(ix) = Rovol / Nexits
         END IF
      END DO

   ELSE
      !       case 1 or 2 -- solve simultaneous equations
      !       find intercept on o axis (coks is 1.0 - ks)
      oint = volint / (Delts * Coks)
      ointsp = REAL(oint, KIND=KIND(ointsp))

      !       find outflow demand for zero volume
      rowad = (Vzerpt - 1) * Ncols + 1
      CALL demand(Ncols, Rchtab(rowad), Nexits, Odfvfg, Odgtfg, Convf, Colind, Outdgt, Funct, &
            & Mxcat, Ncats, MXEXIT, Corel, Volt, Delts, odz, rodz)

      IF (ointsp > rodz) THEN
         !         case 1 -- outflow demands can be met in full
         !         solve simultaneous equations
         CALL solve(Nrows, Ncols, Rchtab, Facta1, oint, Nexits, Odfvfg, Odgtfg, Convf, Colind, &
               & Outdgt, Funct, Mxcat, Ncats, MXEXIT, Corel, Rchno, Messu, Msgfl, Sclu, Datim, &
               & Volt, Delts, Rowpt, Hyecnt, Hywcnt, Vol, O, Ro)

      ELSE
         !         case 2 -- outflow demands cannot be met in full
         Vol = 0.0
         Rowpt = Vzerpt
         !         find the actual outflows -- satisfy as many as poss in full
         !         satisfy others partially or not at all

         Ro = 0.0
         DO ix = 1, Nexits
            tro = Ro + odz(ix)
            IF (tro <= ointsp) THEN
               !             demand met
               O(ix) = odz(ix)
               Ro = tro
            ELSE
               !             demand part met
               O(ix) = ointsp - Ro
               Ro = ointsp
            END IF
         END DO
      END IF

      IF ((Irexit >= 1) .AND. (Irrdem > 0.0)) THEN
         !         an irrigation demand was made before routing
         oseff(Irexit) = Irrdem
         O(Irexit) = Irrdem
         roseff = roseff + Irrdem
         Ro = Ro + Irrdem
      END IF

      !       estimate the volumes of outflow
      Rovol = (Ks * roseff + Coks * Ro) * Delts
      DO ix = 1, Nexits
         Ovol(ix) = (Ks * oseff(ix) + Coks * O(ix)) * Delts
      END DO
   END IF

   IF (Ncats >= 1) THEN
      !       allocate outflows among categories
      CALL catall(Nexits, MXEXIT, oseff, O, Ks, Coks, Delts, Mxcat, Ncats, Cvolt, Corels, Corel, &
            & i1, Cfvol, Mxcusr, Cfvolc, Cfvolp, Cfvolf, Odgtfg, Ncogt, Cogtc, Cogte, Funct, &
            & Irexit, Cfrac, Cvol, Co, Cro, Covol, Crovol)

      IF ((Irexit >= 1) .AND. (Irrdem > 0.0)) THEN
         !         an irrigation demand was made before routing
         DO ic = 1, Ncats
            cirrdm = Cirrwd(ic) / Delts
            Co(Irexit, ic) = cirrdm
            Covol(Irexit, ic) = Cirrwd(ic)
            Cro(ic) = Cro(ic) + cirrdm
            Crovol(ic) = Crovol(ic) + Cirrwd(ic)
         END DO
      END IF
   END IF

END SUBROUTINE route


SUBROUTINE dwrout(Delts, Uunits, Nnode, Ncond, Dts, Dwunit, Os, Ros, Volt, Ivoldw, Idwwq, Mon, &
      & Nxtmon, Day, Ndays, Rchno, Messu, Msgfl, Sclu, Datim, Nodex, Cnode1, Cnode2, &
      & Cshape, Nelev, Ndmax, Ndsurc, Nponda, Nlocin, Ndwqin, Clenth, Cmann, Coff1, &
      & Coff2, Cgeom1, Cgeom2, Cgeom3, Cgeom4, Nweir, Wnode1, Wnode2, Wtype, Woff, Wcd, &
      & Wflap, Wec, Wcd2, Wshape, Wgeom1, Wgeom2, Wgeom3, Wgeom4, Norif, Onode1, Onode2, &
      & Otype, Ooff, Ocd, Oflap, Orat, Oshape, Ogeom1, Ogeom2, Ogeom3, Ogeom4, Dwwqfg, &
      & Dwwqnm, Dwwqun, Dwdeca, Hyecnt, Hywcnt, Ndinit, Cq0, Dwhead, Previn, Previn2, &
      & Prevwq, Prevwq2, Qin, Qic, Vol, O, Ro, Ovol, Rovol, Rodwwq)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE headers
   USE consts
   USE enums
   USE swmm5f
   USE swmm5futil
   USE modxsect
   USE modlink
   USE output
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Use dynamic wave routing algorithm to
   !     find the state of the reach or reservoir at the end of
   !     the time interval and the outflows from it

   !

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Delts
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Nnode
   INTEGER, INTENT(IN) :: Ncond
   INTEGER, INTENT(IN) :: Dts
   INTEGER, INTENT(IN) :: Dwunit
   REAL, INTENT(IN) :: Os
   REAL, INTENT(IN) :: Ros
   REAL(KIND=REAL64), INTENT(IN) :: Volt
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ivoldw
   REAL, INTENT(IN), DIMENSION(Nnode) :: Idwwq
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nodex
   INTEGER, INTENT(IN), DIMENSION(Ncond) :: Cnode1
   INTEGER, INTENT(IN), DIMENSION(Ncond) :: Cnode2
   INTEGER, INTENT(IN), DIMENSION(Ncond) :: Cshape
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nelev
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ndmax
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ndsurc
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nponda
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nlocin
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ndwqin
   REAL, INTENT(IN), DIMENSION(Ncond) :: Clenth
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cmann
   REAL, INTENT(IN), DIMENSION(Ncond) :: Coff1
   REAL, INTENT(IN), DIMENSION(Ncond) :: Coff2
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom1
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom2
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom3
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom4
   INTEGER, INTENT(IN) :: Nweir
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wnode1
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wnode2
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wtype
   REAL, INTENT(IN), DIMENSION(Nweir) :: Woff
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wcd
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wflap
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wec
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wcd2
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wshape
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom1
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom2
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom3
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom4
   INTEGER, INTENT(IN) :: Norif
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Onode1
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Onode2
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Otype
   REAL, INTENT(IN), DIMENSION(Norif) :: Ooff
   REAL, INTENT(IN), DIMENSION(Norif) :: Ocd
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Oflap
   REAL, INTENT(IN), DIMENSION(Norif) :: Orat
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Oshape
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom1
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom2
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom3
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom4
   INTEGER, INTENT(IN) :: Dwwqfg
   REAL, INTENT(IN), DIMENSION(2) :: Dwwqnm
   REAL, INTENT(IN) :: Dwwqun
   REAL, INTENT(IN) :: Dwdeca
   INTEGER, INTENT(IN), DIMENSION(5) :: Hyecnt
   INTEGER, INTENT(IN), DIMENSION(2) :: Hywcnt
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Ndinit
   REAL, INTENT(INOUT), DIMENSION(Ncond) :: Cq0
   INTEGER, INTENT(INOUT) :: Dwhead
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Previn
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Previn2
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Prevwq
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Prevwq2
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Qin
   REAL, INTENT(INOUT), DIMENSION(Ncond) :: Qic
   REAL(KIND=REAL64), INTENT(OUT) :: Vol
   REAL, INTENT(INOUT) :: O
   REAL, INTENT(OUT) :: Ro
   REAL, INTENT(INOUT) :: Ovol
   REAL, INTENT(OUT) :: Rovol
   REAL, INTENT(OUT) :: Rodwwq

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELTS  - simulation interval in seconds
   !     UUNITS - units of simulation, 1-english, 2-si
   !     NNODE  - number of nodes in dw simulated network
   !     NCOND  - number of conduits in dw simulated network
   !     DTS    - dynamic wave time step in seconds
   !     DWUNIT - fortran unit number of file for dw output
   !     DWHEAD - flag indicating if header has been written for this oper
   !     OS     - rate of outflow from each exit of reach at start of interval
   !     ROS    - total rate of outflow from reach at start of interval
   !     VOLT   - volume in the reach after inflow, precip and evap
   !     IVOLDW - inflow volume to this node at this time step
   !     PREVIN - inflow volume at previous time step
   !     PREVIN2- inflow volume at 2 previous time step
   !     IDWWQ  - inflow wq conc to this node at this time step
   !     PREVWQ - inflow wq conc at previous time step
   !     PREVWQ2- inflow wq conc at 2 previous time step
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing error and warning message details
   !     DATIM  - date and time
   !     CNODE1 - upstream conduit node index
   !     CNODE2 - downstream conduit node index
   !     CSHAPE - conduit shape type
   !     NODEX  - node name for each node
   !     NELEV  - invert elevation for each node
   !     NDMAX  - max depth for each node
   !     NDINIT - initial node depth for each node
   !     NDSURC - surcharge depth for each node
   !     NPONDA - ponded area for each node
   !     NLOCIN - inflow flag for each node, indicating which ivoldw timser
   !     NDWQIN - local wq inflow timeseries subscript
   !     CLENTH - length for each conduit
   !     CMANN  - mannings n for each conduit
   !     COFF1  - inlet offset for each conduit
   !     COFF2  - outlet offset for each conduit
   !     CQ0    - initial flow for each conduit
   !     CGEOM1 - first item of shape geometry for each conduit
   !     CGEOM2 - second item of shape geometry for each conduit
   !     CGEOM3 - third item of shape geometry for each conduit
   !     CGEOM4 - fourth item of shape geometry for each conduit
   !     NWEIR  - number of weirs
   !     WNODE1 - upstream node index
   !     WNODE2 - downstream node index
   !     WTYPE  - weir shape type
   !     WOFF   - weir offset
   !     WCD    - weir dicharge coefficient
   !     WFLAP  - flap gate present: yes1 or no0
   !     WEC    - number of end contractions for tranv or trapez weir
   !     WCD2   - discharge coeff for triangular ends of trapez weir
   !     WSHAPE - weir shape type
   !     WGEOM1 - first item of shape geometry
   !     WGEOM2 - second item of shape geometry
   !     WGEOM3 - third item of shape geometry
   !     WGEOM4 - fourth item of shape geometry
   !     NORIF  - number of orifices
   !     ONODE1 - upstream node index
   !     ONODE2 - downstream node index
   !     OTYPE  - orifice type code
   !     OOFF   - amt o bottom is offset above the invert of inlet node
   !     OCD    - orifice discharge coefficient
   !     OFLAP  - flap gate present: yes1 or no0
   !     ORAT   - time in decimal hours to open orifice
   !     OSHAPE - orifice shape type
   !     OGEOM1 - first item of shape geometry
   !     OGEOM2 - second item of shape geometry
   !     OGEOM3 - third item of shape geometry
   !     OGEOM4 - fourth item of shape geometry
   !     DWWQFG - dw water quality flag
   !     DWWQNM - name of wq constituent
   !     DWWQUN - name of wq units
   !     DWDECA - wq decay rate
   !     HYECNT - count of error messages for section HYDR
   !     HYWCNT - count of warning messages for section HYDR
   !     VOL    - volume of water in reach above bed
   !     O      - rate of outflow from each reach exit at end of interval
   !     RO     - total rate of outflow from reach at end of interval
   !     OVOL   - volume of water leaving reach in an interval by exit
   !     ROVOL  - total volume of water leaving reach in an interval
   !     RODWWQ - conc of wq constituent in water leaving the reach
   !     QIN    - initial conc of wq constituent in each node
   !     QIC    - initial conc of wq constituent in each conduit

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: cdepth, cdunit, cfunit, coutfl, cvol, cvunit, cwq, cwqunit
   CHARACTER(10), DIMENSION(Nnode) :: ctag10
   CHARACTER(4) :: ctag4
   CHARACTER(8) :: ctag8
   INTEGER :: deltsi, ecount, j, k, lerrorcode, ltype, retcod, sgrp
   TYPE(textinflow), TARGET, DIMENSION(Nnode - 1) :: inflows, inflowswq
   LOGICAL :: isok
   INTEGER, DIMENSION(5) :: newd5
   INTEGER, DIMENSION(6) :: newdat, sdatim
   REAL(KIND=REAL64), DIMENSION(6) :: xc, xn
   REAL(KIND=REAL64), DIMENSION(4) :: xx

   !  + + + FUNCTIONS + + +
   !      LOGICAL          xsect_setParams

   INTEGER, EXTERNAL :: ckuser

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   !      EXTERNAL         dynwave_execute, node_setParams, link_setParams,
   !     1                 xsect_setParams

   EXTERNAL createobjects, initpointers, node_setparams, omsg, omsti, setdefaults, timadd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     variables to pass in (added to the osv):
   !     DTS           -- integer, dynamic wave time step

   !     note: assume last one in list is the outfall, type is free
   !     NNODE         -- integer, number of nodes
   !     NODEX(NNODE)  -- real, node name
   !     NELEV(NNODE)  -- real, invert elevation
   !     NDMAX(NNODE)  -- real, max depth for this node
   !     NDINIT(NNODE) -- real, initial node depth
   !     NDSURC(NNODE) -- real, surcharge depth for this node
   !     NPONDA(NNODE) -- real, ponded area for this node
   !     NLOCIN(NNODE) -- real, inflow flag for each node, indicating which ivoldw timser
   !     NDWQIN(NNODE) -- real, local wq inflow timeseries subscript

   !     NCOND         -- integer, number of conduits
   !     CNODE1(NCOND) -- integer, upstream conduit node index
   !     CNODE2(NCOND) -- integer, downstream conduit node index
   !     CLENTH(NCOND) -- real, conduit length
   !     CMANN(NCOND)  -- real, conduit mannings n
   !     COFF1(NCOND)  -- real, inlet offset
   !     COFF2(NCOND)  -- real, outlet offset
   !     CQ0(NCOND)    -- real, initial flow
   !     CSHAPE(NCOND) -- integer, conduit shape type
   !     CGEOM1(NCOND) -- real, first item of shape geometry
   !     CGEOM2(NCOND) -- real, second item of shape geometry
   !     CGEOM3(NCOND) -- real, third item of shape geometry
   !     CGEOM4(NCOND) -- real, fourth item of shape geometry

   !     NWEIR         -- integer, number of weirs
   !     WNODE1(NWEIR) -- integer, upstream node index
   !     WNODE2(NWEIR) -- integer, downstream node index
   !     WTYPE(NWEIR)  -- integer, weir shape type
   !     WOFF(NWEIR)   -- real, weir offset
   !     WCD(NWEIR)    -- real, weir dicharge coefficient
   !     WFLAP(NWEIR)  -- integer, flap gate present: yes1 or no0
   !     WEC(NWEIR)    -- integer, number of end contractions for tranv or trapez weir
   !     WCD2(NWEIR)   -- real, discharge coeff for triangular ends of trapez weir
   !     WSHAPE(NWEIR) -- integer, weir shape type
   !     WGEOM1(NWEIR) -- real, first item of shape geometry
   !     WGEOM2(NWEIR) -- real, second item of shape geometry
   !     WGEOM3(NWEIR) -- real, third item of shape geometry
   !     WGEOM4(NWEIR) -- real, fourth item of shape geometry

   !     NORIF         -- integer, number of orifices
   !     ONODE1(NORIF) -- integer, upstream node index
   !     ONODE2(NORIF) -- integer, downstream node index
   !     OTYPE(NORIF)  -- integer, orifice type code
   !     OOFF(NORIF)   -- real, amt o bottom is offset above the invert of inlet node
   !     OCD(NORIF)    -- real, orifice discharge coefficient
   !     OFLAP(NORIF)  -- integer, flap gate present: yes1 or no0
   !     ORAT(NORIF)   -- real, time in decimal hours to open orifice
   !     OSHAPE(NORIF) -- integer, orifice shape type
   !     OGEOM1(NORIF) -- real, first item of shape geometry
   !     OGEOM2(NORIF) -- real, second item of shape geometry
   !     OGEOM3(NORIF) -- real, third item of shape geometry
   !     OGEOM4(NORIF) -- real, fourth item of shape geometry

   !     DWWQFG        -- integer, dw water quality flag
   !     DWWQNM(2)     -- real, name of wq constituent
   !     DWWQUN        -- real, name of wq units
   !     DWDECA        -- real, wq decay rate

   !     conduit types
   !     DUMMY: 0
   !     CIRCULAR: 1
   !     FORCE_MAIN: 2
   !     FILLED_CIRCULAR: 3
   !     EGGSHAPED: 4
   !     HORSESHOE: 5
   !     GOTHIC: 6
   !     CATENARY: 7
   !     SEMIELLIPTICAL: 8
   !     BASKETHANDLE: 9
   !     SEMICIRCULAR: 10
   !     RECT_CLOSED: 11
   !     RECT_OPEN: 12
   !     RECT_TRIANG: 13
   !     RECT_ROUND: 14
   !     MOD_BASKET: 15
   !     TRAPEZOIDAL: 16
   !     TRIANGULAR: 17
   !     PARABOLIC: 18
   !     POWERFUNC: 19
   !     HORIZ_ELLIPSE: 20
   !     VERT_ELLIPSE: 21
   !     ARCH: 22

   !      write(messu,*) 'DWROUT: invol, VOLT, os ',INVOL,VOLT,OS

   NObjects(E_NODE) = Nnode
   NNodes(E_OUTFALL) = 1
   NObjects(LINK) = Ncond + Norif + Nweir
   NLinks(E_CONDUIT) = Ncond
   NLinks(E_ORIFICE) = Norif
   NLinks(E_WEIR) = Nweir

   NObjects(E_GAGE) = 0
   NObjects(E_POLLUT) = 0
   !       dynamic wave water quality is on
   IF (Dwwqfg > 0) NObjects(E_POLLUT) = 1
   NObjects(E_TSERIES) = 0

   CALL initpointers !project
   CALL createobjects !project
   CALL setdefaults !project

   IF (Uunits == 1) THEN
      !       english
      UNitsystem = US
   ELSE
      !       metric
      UNitsystem = SI
   END IF

   k = 0
   DO j = 1, Nnode
      ltype = JUNCTION ! junction
      !         this is the outfall
      IF (j == Nnode) ltype = E_OUTFALL
      ! outfall
      !hard-code node counters
      IF (ltype == JUNCTION) THEN
         k = k + 1
         xn(1) = Nelev(j)
         xn(2) = Ndmax(j)
         xn(3) = Ndinit(j)
         xn(4) = Ndsurc(j)
         xn(5) = Nponda(j)
      ELSE IF (ltype == E_OUTFALL) THEN
         k = 1 ! only one outfall
         xn(1) = Nelev(j)
         xn(2) = FREE_OUTFALL !outfall type
         xn(3) = Ndinit(j) + Nelev(j) !fixedStage
         xn(4) = 0 !tideCurve, index of tidal stage curve
         xn(5) = 0 !stageSeries, index of outfall stage time series
         xn(6) = 0 !hasFlapGate, true(ie 1) if contains flap gate, false(ie 0) no
      END IF
      !        write(messu,*) 'DWROUT: setting node ',j,ltype,k,xn
      IF (Dwhead == 0) Qin(j) = 0.0
      CALL node_setparams(j, ltype, k, xn, Qin(j))
      NOde(j)%rptflag = .TRUE. !this is was done in report_readoption
      NULLIFY(NOde(j)%treatment) !this version no treatment
   END DO

   ltype = E_CONDUIT
   DO j = 1, Ncond
      xc(1) = Clenth(j)
      xc(2) = Cmann(j)
      xc(3) = Coff1(j)
      xc(4) = Coff2(j)
      xc(5) = Cq0(j)
      xc(6) = 0.0
      IF (Dwhead == 0) Qic(j) = 0.0
      !        write(messu,*) 'DWROUT: setting link ',j,ltype,
      !     1                 CNODE1(J),CNODE2(J),xc
      CALL link_setparams(j, ltype, Cnode1(j), Cnode2(j), j, xc, Qic(j))
      xx(1) = Cgeom1(j)
      xx(2) = Cgeom2(j)
      xx(3) = Cgeom3(j)
      xx(4) = Cgeom4(j)
      isok = xsect_setparams(ARrlink(j)%xsect, Cshape(j), xx, REAL(ucf(LENGTH), KIND=KIND(xx)))
      !for normal conduit
      ARrlink(j)%rptflag = .TRUE. !this is was done in report_readoption
   END DO

   IF (Nweir > 0) THEN
      !       weirs
      ltype = E_WEIR
      DO j = 1, Nweir
         xc(1) = Wtype(j)
         xc(2) = Woff(j)
         xc(3) = Wcd(j)
         xc(4) = Wflap(j)
         xc(5) = Wec(j)
         xc(6) = Wcd2(j)
         CALL link_setparams(j + Ncond, ltype, Wnode1(j), Wnode2(j), j, xc, 0.0)
         xx(1) = Wgeom1(j)
         xx(2) = Wgeom2(j)
         xx(3) = Wgeom3(j)
         xx(4) = Wgeom4(j)
         isok = xsect_setparams(ARrlink(j + Ncond)%xsect, Wshape(j), xx, REAL(ucf(LENGTH), KIND= &
               KIND(xx)))
         ARrlink(j + Ncond)%rptflag = .TRUE. !this is was done in report_readoption
      END DO
   END IF

   IF (Norif > 0) THEN
      !       orifices
      ltype = E_ORIFICE
      DO j = 1, Norif
         xc(1) = Otype(j)
         xc(2) = Ooff(j)
         xc(3) = Ocd(j)
         xc(4) = Oflap(j)
         xc(5) = Orat(j)
         xc(6) = 0.0
         CALL link_setparams(j + Ncond + Nweir, ltype, Onode1(j), Onode2(j), j, xc, 0.0)
         xx(1) = Ogeom1(j)
         xx(2) = Ogeom2(j)
         xx(3) = Ogeom3(j)
         xx(4) = Ogeom4(j)
         isok = xsect_setparams(ARrlink(j + Ncond + Nweir)%xsect, Oshape(j), xx, REAL(ucf(LENGTH), &
               KIND=KIND(xx)))
         ARrlink(j + Ncond + Nweir)%rptflag = .TRUE. !this is was done in report_readoption
      END DO
   END IF

   ROutemodel = DW
   STartdate = datetime_encodedate(1900, 1, 1) !datetime_strToDate
   STarttime = datetime_encodetime(0, 0, 0) !datetime_strToTime

   IF (Dwhead == 0) THEN
      deltsi = INT(Delts, KIND=KIND(deltsi))
   ELSE
      deltsi = INT(Delts * 2, KIND=KIND(deltsi))!run for twice as long as needed to allow for spin up time
   END IF
   ENddate = datetime_encodedate(1900, 1, 1) !datetime_strToDate
   ENdtime = datetime_encodetime(0, 0, deltsi) !datetime_strToTime

   STartdrydays = 0 !number of antecedent dry days

   ALlowponding = .FALSE.
   SLopeweighting = .TRUE.
   SKipsteadystate = .FALSE.
   IGnorerainfall = .FALSE.
   IGnoresnowmelt = .TRUE.
   IGnoregwater = .TRUE.
   IGnorerouting = .FALSE.
   IGnorequality = .TRUE.
   !       dynamic wave water quality is on
   IF (Dwwqfg > 0) IGnorequality = .FALSE.
   INertdamping = NO_DAMPING !InertDampingWords, w_PARTIAL, w_FULL
   NOrmalflowltd = SLOPE !NormalFlowType !0, means NO

   !set routing step size in seconds
   WEtstep = 900 ! Runoff wet time step (secs)
   DRystep = 3600 ! Runoff dry time step (secs)
   ROutestep = Dts !20
   REportstep = INT(Delts, KIND=KIND(REportstep))! Reporting time step (secs)
   STartdrydays = 0.0 ! Antecedent dry days, DRY_DAYS

   FOrcemaineqn = D_W !ForceMainType

   LInkoffsets = DEPTH_OFFSET !OffsetType

   COmpatibility = SWMM5
   !RouteStep is set to 5 minutes in setDefault()
   !LengtheningStep = MAX(0.0, RouteStep) !if 0, then no lengthening of conduit for DW routing

   COurantfactor = 0.0 !variable time step option not used, needs to be >= 0.0 and <= 2.0

   ! --- minimum surface area (ft2 or sq. meters) associated with nodes
   !     under dynamic wave flow routing
   MInsurfarea = 0.0

   !minimum conduit slope, needs to be >= 0.0 and < 1; SWMM input file enters %
   MInslope = 0 !0.05

   TMpdir = "C:\Temp"

   DO j = 1, Ncond
      !assume each conduit has only one barrels
      COnduit(ARrlink(j)%subindex)%barrels = 1
      !--- assume link is not a culvert
      ARrlink(j)%xsect%culvertcode = 0
   END DO

   !     construct external inflow to each node in the network
   IF (.NOT.allocated(OTsers)) ALLOCATE(OTsers(Nnode))
   DO j = 1, Nnode
      OTsers(j)%datatype = E_TSERIES
      IF (Dwhead == 0) THEN
         Previn(j) = 0.0
         Previn2(j) = 0.0
         ALLOCATE(OTsers(j)%odates(3))
         ALLOCATE(OTsers(j)%ovalues(3))
         IF (associated(OTsers(j)%odates) .AND. associated(OTsers(j)%ovalues)) THEN
            OTsers(j)%odates(1) = STartdate + STarttime
            OTsers(j)%odates(2) = OTsers(j)%odates(1) + (Delts / 86400.0)
            OTsers(j)%odates(3) = OTsers(j)%odates(2) + (Delts / 86400.0)
            OTsers(j)%ovalues(1) = Previn(j) / Delts
            OTsers(j)%ovalues(2) = Ivoldw(j) / Delts
            OTsers(j)%ovalues(3) = Ivoldw(j) / Delts
            !             write(messu,*) 'DWROUT: oTsers ',oTsers(J)%ovalues(1),
            !     1                                        oTsers(J)%ovalues(2),
            !     1                                        oTsers(J)%ovalues(3)
         END IF
      ELSE
         !         when running 2 steps to deal with instability issue
         ALLOCATE(OTsers(j)%odates(4))
         ALLOCATE(OTsers(j)%ovalues(4))
         IF (associated(OTsers(j)%odates) .AND. associated(OTsers(j)%ovalues)) THEN
            OTsers(j)%odates(1) = STartdate + STarttime
            OTsers(j)%odates(2) = OTsers(j)%odates(1) + (Delts / 86400.0)
            OTsers(j)%odates(3) = OTsers(j)%odates(2) + (Delts / 86400.0)
            OTsers(j)%odates(4) = OTsers(j)%odates(3) + (Delts / 86400.0)
            OTsers(j)%ovalues(1) = Previn2(j) / Delts
            OTsers(j)%ovalues(2) = Previn(j) / Delts
            OTsers(j)%ovalues(3) = Ivoldw(j) / Delts
            OTsers(j)%ovalues(4) = Ivoldw(j) / Delts
            !             write(messu,*) 'DWROUT: oTsers ',oTsers(J)%ovalues(1),
            !     1                                        oTsers(J)%ovalues(2),
            !     1                                        oTsers(J)%ovalues(3)
         END IF
      END IF
   END DO
   DO j = 1, Nnode - 1
      inflows(j)%param = -1 !flow
      inflows(j)%datatype = FLOW_INFLOW !or EXTERNAL_INFLOW, user-supplied external inflow
      inflows(j)%TSeries = INT(j, KIND=KIND(inflows(j)%TSeries))
      inflows(j)%basepat = 1
      inflows(j)%cfactor = 1.0
      inflows(j)%sfactor = 1.0
      inflows(j)%baseline = 0.0
      NULLIFY(inflows(j)%next)
      NOde(j)%extinflow => inflows(j)
   END DO

   IF (Dwwqfg > 0) THEN
      !       dynamic wave water quality is on
      !        write(messu,*) 'in dwrout, setting wq timsers'

      !       DWWQFG        -- integer, dw water quality flag
      !       DWWQNM(2)     -- real, name of wq constituent
      !       DWWQUN        -- real, name of wq units
      !       DWDECA        -- real, wq decay rate

      ! --- save values for pollutant object
      WRITE(ctag8, "(2A4)") Dwwqnm(1), Dwwqnm(2)
      POllut(1)%id = ctag8

      !MG/L, UG/L, or #/L
      WRITE(ctag4, "(1A4)") Dwwqun
      POllut(1)%units = 1
      POllut(1)%mcf = ucf(MASS)
      IF (ctag4 == "UG/L") THEN
         POllut(1)%units = 2
         POllut(1)%mcf = ucf(MASS) / 1000.0
      ELSE IF (ctag4 == " #/L") THEN
         POllut(1)%units = 3
         POllut(1)%mcf = 1.0
      END IF

      POllut(1)%pptconcen = 0.0 !x(0) Rain Concen.
      POllut(1)%gwconcen = 0.0 !x(1) GW Concen.
      POllut(1)%rdiiconcen = 10.0 !x(2) I&I Concen.
      POllut(1)%kdecay = Dwdeca / 86400.0 ! Decay Coeff.
      POllut(1)%snowonly = .FALSE.
      POllut(1)%copollut = -1
      POllut(1)%cofraction = 0.0
      POllut(1)%dwfconcen = 0.0 !(5.0.017 - LR)

      !Assign timeseries
      IF (.NOT.allocated(OTserswq)) ALLOCATE(OTserswq(Nnode))
      DO j = 1, Nnode
         OTserswq(j)%datatype = E_TSERIES
         IF (Dwhead == 0) THEN
            Prevwq(j) = 0.0
            Prevwq2(j) = 0.0
            ALLOCATE(OTserswq(j)%odates(3))
            ALLOCATE(OTserswq(j)%ovalues(3))
            IF (associated(OTserswq(j)%odates) .AND. associated(OTserswq(j)%ovalues)) THEN
               OTserswq(j)%odates(1) = STartdate + STarttime
               OTserswq(j)%odates(2) = OTserswq(j)%odates(1) + (Delts / 86400.0)
               OTserswq(j)%odates(3) = OTserswq(j)%odates(2) + (Delts / 86400.0)
               OTserswq(j)%ovalues(1) = Prevwq(j)
               OTserswq(j)%ovalues(2) = Idwwq(j)
               OTserswq(j)%ovalues(3) = Idwwq(j)
            END IF
         ELSE
            !           when running 2 steps to deal with instability issue
            ALLOCATE(OTserswq(j)%odates(4))
            ALLOCATE(OTserswq(j)%ovalues(4))
            IF (associated(OTserswq(j)%odates) .AND. associated(OTserswq(j)%ovalues)) THEN
               OTserswq(j)%odates(1) = STartdate + STarttime
               OTserswq(j)%odates(2) = OTserswq(j)%odates(1) + (Delts / 86400.0)
               OTserswq(j)%odates(3) = OTserswq(j)%odates(2) + (Delts / 86400.0)
               OTserswq(j)%odates(4) = OTserswq(j)%odates(3) + (Delts / 86400.0)
               OTserswq(j)%ovalues(1) = Prevwq2(j)
               OTserswq(j)%ovalues(2) = Prevwq(j)
               OTserswq(j)%ovalues(3) = Idwwq(j)
               OTserswq(j)%ovalues(4) = Idwwq(j)
            END IF
         END IF
      END DO
      DO j = 1, Nnode - 1
         inflowswq(j)%param = 1
         inflowswq(j)%datatype = CONCEN_INFLOW
         inflowswq(j)%TSeries = INT(j, KIND=KIND(inflowswq(j)%TSeries))
         inflowswq(j)%basepat = -1
         inflowswq(j)%cfactor = 1.0
         inflowswq(j)%sfactor = 1.0
         inflowswq(j)%baseline = 0.0
         NULLIFY(inflowswq(j)%next)
         NOde(j)%extinflow => inflows(j)
         IF (associated(NOde(j)%extinflow)) THEN
            inflowswq(j)%next => NOde(j)%extinflow
            NOde(j)%extinflow => inflowswq(j)
         ELSE
            NOde(j)%extinflow => inflowswq(j)
         END IF
      END DO
      !        write(messu,*) 'in dwrout, end setting wq timsers'
   END IF
   !     end of water quality inputs

   IF (Dwunit > 0 .AND. Dwhead == 0) THEN
      !       write header to file
      DO j = 1, Nnode
         WRITE(ctag10(j), "(6X,A4)") Nodex(j)
         !write(dwunit,*) ctag10(j)
      END DO
      coutfl = "   OUTFLOW"
      cdepth = "     DEPTH"
      cvol = "    VOLUME"
      cwq = "    WQCONC"
      IF (Dwwqfg == 0) THEN
         WRITE(Dwunit, "(A30,300(A10))") "                              ", &
               & (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode)
         WRITE(Dwunit, "(A30,300(A10))") "                              ", (coutfl, j = 1, Nnode), &
               & (cdepth, j = 1, Nnode), (cvol, j = 1, Nnode)
         IF (Uunits == 1) THEN
            !           english
            cfunit = "     (cfs)"
            cdunit = "      (ft)"
            cvunit = "     (ft3)"
            WRITE(Dwunit, "(A30,300(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode)
         ELSE
            !           metric
            cfunit = "     (cms)"
            cdunit = "       (m)"
            cvunit = "     ( m3)"
            WRITE(Dwunit, "(A30,300(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode)
         END IF
      ELSE
         !         wq is on
         WRITE(Dwunit, "(A30,400(A10))") "                              ", &
               & (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode), &
               & (ctag10(j), j = 1, Nnode)
         WRITE(Dwunit, "(A30,400(A10))") "                              ", (coutfl, j = 1, Nnode), &
               & (cdepth, j = 1, Nnode), (cvol, j = 1, Nnode), (cwq, j = 1, Nnode)
         IF (Uunits == 1) THEN
            !           english
            cfunit = "     (cfs)"
            cdunit = "      (ft)"
            cvunit = "     (ft3)"
            cwqunit = "      " // ctag4
            WRITE(Dwunit, "(A30,400(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode), &
                  & (cwqunit, j = 1, Nnode)
         ELSE
            !           metric
            cfunit = "     (cms)"
            cdunit = "       (m)"
            cvunit = "     ( m3)"
            cwqunit = "      " // ctag4
            WRITE(Dwunit, "(A30,400(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode), &
                  & (cwqunit, j = 1, Nnode)
         END IF
      END IF
   END IF

   !     DATIM is the date/time at the end of the current HSPF interval,
   !     we need to know when this interval began
   sdatim(1) = Datim(1)
   sdatim(2) = Datim(2)
   sdatim(3) = Datim(3)
   sdatim(4) = Datim(4)
   sdatim(5) = Datim(5)
   sdatim(6) = 0
   CALL timadd(sdatim, 1, 1, -1 * deltsi, newdat)
   newd5(1) = newdat(1)
   newd5(2) = newdat(2)
   newd5(3) = newdat(3)
   newd5(4) = newdat(4)
   newd5(5) = newdat(5)

   !      write(messu,*) 'in dwrout, about to call swmm_run'
   IF (Dwhead == 0) THEN
      !use -1 to indicate first time, need to write all
      lerrorcode = swmm_run("", "", "", -1 * Dwunit, newd5)
   ELSE
      lerrorcode = swmm_run("", "", "", Dwunit, newd5)
   END IF

   !     check for external cancel command
   retcod = ckuser()
   IF (retcod/=0) THEN
      lerrorcode = 1
      CALL omsti(lerrorcode)
      sgrp = 54
      ecount = 0
      CALL omsg(Messu, Msgfl, Sclu, sgrp, ecount)
   END IF

   IF (lerrorcode/=0) THEN
      !write(messu,*) 'swmm error code ',lerrorcode
      Vol = 0.0
      O = 0.0
      Ro = 0.0
      Ovol = 0.0
      Rovol = 0.0
      Rodwwq = 0.0
      CALL omsti(lerrorcode)
      sgrp = 55
      ecount = 0
      CALL omsg(Messu, Msgfl, Sclu, sgrp, ecount)
   END IF

   !The resulting nodes' and links' flow, depth, and volume outputs are
   !saved in the onodes array and olinks array.
   !Each element of the onodes or olinks array has 3 arrays, oflow, odepth, and ovolume
   !that contain output values for each reporting steps in TSDateTime
   !For example, if you want to see the depth of 2nd node at reporting step number 4, access it as
   !below
   !  onodes(2)%odepth(4)
   !             if you want to see the flow of 1st conduit at reporting step number 3, access it as
   ! below
   !  olinks(1)%oflow(3)
   !             if you want to see the pollutant of 4th node at reporting step number 5, access it
   ! as below
   !  onodes(4)%oQual1(5)

   IF (lerrorcode == 0) THEN
      !       set initial conditions for next time in
      IF (Dwhead == 1) THEN
         !         NDINIT(NNODE) -- real, initial node depth, ft or m
         DO j = 1, Nnode
            !           set initial depth in each node
            !           write(messu,*) 'DWROUT: reset node depth ',
            !     1                      j,NDINIT(j),onodes(j)%odepth(1)
            Ndinit(j) = REAL(ONodes(j)%odepth(1), KIND=KIND(Ndinit(j)))
            !            write(messu,*) 'node depth ',ndinit(j)
            !             wq flag is on, save initial condition for next time
            IF (Dwwqfg > 0) Qin(j) = REAL(ONodes(j)%oqual1(1), KIND=KIND(Qin(j)))
         END DO

         !         CQ0(NCOND)    -- real, initial flow in conduit, cfs or cms
         DO j = 1, Ncond
            !           set initial flow in each conduit
            !            write(messu,*) 'DWROUT: reset conduit flow ',
            !     1                      j,CQ0(J),olinks(j)%oflow(1)
            Cq0(j) = REAL(OLinks(j)%oflow(1), KIND=KIND(Cq0(j)))
            !            write(messu,*) 'conduit flow ',cq0(j)
            !             wq flag is on, save initial condition for next time
            IF (Dwwqfg > 0) Qic(j) = REAL(OLinks(j)%oqual1(1), KIND=KIND(Qic(j)))
         END DO
      END IF

      DO j = 1, Nnode
         Previn2(j) = Previn(j)
         Previn(j) = Ivoldw(j)
         IF (Dwwqfg > 0) THEN
            Prevwq2(j) = Prevwq(j)
            Prevwq(j) = Idwwq(j)
         END IF
      END DO

      !       VOL    - volume of water in reach above bed
      !       O      - rate of outflow from each reach exit at end of interval
      !       RO     - total rate of outflow from reach at end of interval
      !       OVOL   - volume of water leaving reach in an interval by exit
      !       ROVOL  - total volume of water leaving reach in an interval

      !       return volume of water coming out bottom node
      !        write(messu,*) 'in dwrout nnode ',nnode
      IF (Dwhead == 0) THEN
         Ovol = REAL(((0.5 * Ros) + (0.5 * ONodes(Nnode)%oflow(1))) * Delts, KIND=KIND(Ovol))
      ELSE
         Ovol = REAL(((0.5 * Ros) + (0.5 * ONodes(Nnode)%oflow(2))) * Delts, KIND=KIND(Ovol))
      END IF
      !        write(messu,*) 'DWROUT: ovol ',ovol,IVOLDW(NNODE)
      Ovol = Ovol + Ivoldw(Nnode)

      !       find volume in system at end of interval
      Vol = Volt - Ovol

      !       return flow rate out of bottom node
      O = Ivoldw(Nnode) / Delts
      IF (Dwhead == 0) THEN
         O = REAL(O + ONodes(Nnode)%oflow(1), KIND=KIND(O))
      ELSE
         O = REAL(O + ONodes(Nnode)%oflow(2), KIND=KIND(O))
      END IF

      !       only 1 exit here
      Ro = O
      Rovol = Ovol

      Rodwwq = 0.0
      IF (Dwwqfg > 0) THEN
         !         dw wq is on
         !         return conc of wq coming out bottom node
         IF (Dwhead == 0) THEN
            Rodwwq = REAL(ONodes(Nnode)%oqual1(1), KIND=KIND(Rodwwq))
         ELSE
            Rodwwq = REAL(ONodes(Nnode)%oqual1(2), KIND=KIND(Rodwwq))
         END IF
      END IF

      Dwhead = 1
      CALL output_close
      !        write(messu,*) 'DWROUT: rovol, rodwwq ',rovol,rodwwq
   END IF

   DO j = 1, Nnode
      DEALLOCATE(OTsers(j)%odates)
      NULLIFY(OTsers(j)%odates)
      DEALLOCATE(OTsers(j)%ovalues)
      NULLIFY(OTsers(j)%ovalues)
      IF (allocated(OTserswq)) THEN
         DEALLOCATE(OTserswq(j)%odates)
         NULLIFY(OTserswq(j)%odates)
         DEALLOCATE(OTserswq(j)%ovalues)
         NULLIFY(OTserswq(j)%ovalues)
      END IF
   END DO
   DEALLOCATE(OTsers)
   IF (allocated(OTserswq)) DEALLOCATE(OTserswq)

END SUBROUTINE dwrout


SUBROUTINE solve(Nrows, Ncols, Rchtab, Facta1, Oint, Nexits, Odfvfg, Odgtfg, Convf, Colind, &
      & Outdgt, Funct, Mxcat, Ncats, Maxex, Corel, Rchno, Messu, Msgfl, Sclu, Datim, &
      & Volt, Delts, Rowpt, Hyecnt, Hywcnt, Vol, O, Ro)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXEXI.INC'

   !  + + + PURPOSE + + +
   !     Solve the simultaneous equations used in case 1.  This might
   !     involve searching thru RCHTAB to find the appropriate
   !     segment of the O vs VOL curve.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Ncols
   REAL, INTENT(IN), DIMENSION(1000) :: Rchtab
   REAL, INTENT(IN) :: Facta1
   REAL(KIND=REAL64), INTENT(IN) :: Oint
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odfvfg
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Odgtfg
   REAL, INTENT(IN) :: Convf
   REAL, INTENT(IN), DIMENSION(Nexits) :: Colind
   REAL, INTENT(IN), DIMENSION(Nexits) :: Outdgt
   INTEGER, INTENT(IN), DIMENSION(Nexits) :: Funct
   INTEGER, INTENT(IN) :: Mxcat
   INTEGER, INTENT(IN) :: Ncats
   INTEGER, INTENT(IN) :: Maxex
   REAL, INTENT(IN), DIMENSION(Maxex, Mxcat) :: Corel
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL(KIND=REAL64), INTENT(IN) :: Volt
   REAL, INTENT(IN) :: Delts
   INTEGER, INTENT(INOUT) :: Rowpt
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Hyecnt
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Hywcnt
   REAL(KIND=REAL64), INTENT(INOUT) :: Vol
   REAL, INTENT(OUT), DIMENSION(Nexits) :: O
   REAL, INTENT(INOUT) :: Ro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NROWS  - number of rows in ftable
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     FACTA1 - term in eq 18 = 1.0/(COKS*DELTS)
   !     OINT   - intercept of eq 4 on the o axis
   !     NEXITS - number of exits from the operation
   !     ODFVFG - flag indicating outflow as function of volume for each exit
   !     ODGTFG - flag indicating outflow as function of time for each exit
   !     CONVF  - f(vol) adjustment factor
   !     COLIND - column containing outflow demand (may require interp between 2)
   !     OUTDGT - current time varing outflow demand amount
   !     FUNCT  - user-specified function for combining outflow demand components
   !     MXCAT  - max number of categories
   !     NCATS  - number of categories active
   !     MAXEX  - maximum number of exits
   !     COREL  - current time-varying outflow demand amount for each category
   !              adjusted for category shortage
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing error and warning message details
   !     DATIM  - date and time of day
   !     VOLT   - volume in the reach after inflow, precip and evap
   !     DELTS  - simulation interval in seconds
   !     ROWPT  - starting row to search in ftable, updated for next time
   !     HYECNT - count of error messages for section HYDR
   !     HYWCNT - count of warning messages for section HYDR
   !     VOL    - volume of water in reach above bed
   !     O      - rate of outflow from each reach exit at end of interval
   !     RO     - total rate of outflow from reach at end of interval

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: det, detv, facta2, factb2, factc2, v
   REAL :: diff, factr, rod1, rod2, v1, v2, vr4
   INTEGER :: idummy, j, move, premov, rowad1, rowad2, sgrp
   REAL, DIMENSION(MXEXIT) :: od1, od2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL demand, omsg, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     premov will be used to check whether we are in a trap
   !     initially, set to an arbitrary value not= -1 or 1
   premov = -20
   Loop_1_1: DO

      !     dountil MOVE= 0
      !       get the volumes and outflow demands which apply to this
      !       segment of the o vs vol curve
      rowad1 = (Rowpt - 1) * Ncols + 1
      v1 = Rchtab(rowad1 + 2)
      CALL demand(Ncols, Rchtab(rowad1), Nexits, Odfvfg, Odgtfg, Convf, Colind, Outdgt, Funct, &
            & Mxcat, Ncats, MXEXIT, Corel, Volt, Delts, od1, rod1)

      rowad2 = (Rowpt) * Ncols + 1
      v2 = Rchtab(rowad2 + 2)
      CALL demand(Ncols, Rchtab(rowad2), Nexits, Odfvfg, Odgtfg, Convf, Colind, Outdgt, Funct, &
            & Mxcat, Ncats, MXEXIT, Corel, Volt, Delts, od2, rod2)

      !       do a trial solve of the equations
      !       facta1 is evaluated by the run interpreter= 1/(coks*delts)
      !       factb1= 1,
      !       factc1= oint

      facta2 = rod1 - rod2
      factb2 = v2 - v1
      factc2 = v2 * rod1 - v1 * rod2

      !       find the determinants
      det = Facta1 * factb2 - facta2
      IF ((abs(det)) <= 0.0) THEN
         !         error -- system is indeterminate
         CALL omstd(Datim)
         CALL omsti(Rchno)
         CALL omstr(v1)
         CALL omstr(v2)
         CALL omstr(rod1)
         CALL omstr(rod2)
         sgrp = 1
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Hyecnt(1))
         det = 0.0001
      END IF
      detv = Oint * factb2 - factc2
      v = detv / det
      !         avoid underflow
      IF (v < 0.0) v = 0.0

      !       check whether v is between v1 and v2. if not, indicate which
      !       way to move in rchtab. if v requires extrapolation of the
      !       table, give a warning and indicate to stay in the last
      !       interval.

      IF (v > v2) THEN
         !         move up
         move = 1
         Rowpt = Rowpt + 1
         !         check for extrapolation
         IF (Rowpt == Nrows) THEN
            !           warn that extrapolation of rchtab will take place
            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omsti(Nrows)
            CALL omstr(v1)
            CALL omstr(v2)
            !           need real version of v for message routine
            vr4 = REAL(v, KIND=KIND(vr4))
            CALL omstr(vr4)
            sgrp = 6
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Hywcnt(1))
            Rowpt = Rowpt - 1
            move = 0
         END IF
      ELSE IF (v < v1) THEN
         !         move down
         move = -1
         Rowpt = Rowpt - 1
      ELSE
         !         we are there
         move = 0
      END IF

      !       check whether algorithm is in a trap, yo-yoing back and forth
      idummy = move + premov
      IF (idummy == 0) THEN
         !         error - trapped with an oscillating condition
         CALL omstd(Datim)
         CALL omsti(Rchno)
         CALL omsti(move)
         CALL omsti(premov)
         sgrp = 2
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Hyecnt(2))
         !         get out of the trap by settling in this segment of the curve
         move = 0
         !         leave rowpt at whatever value it now has
      END IF

      premov = move
      IF (move == 0) THEN
         !     end dountil

         !     found the solution
         Vol = v
         Ro = REAL(Oint - Facta1 * Vol, KIND=KIND(Ro))
         IF (Vol < 1.0E-5) THEN
            !       avoid underflow
            !thj    next line added to make material balance correct
            Ro = REAL(Oint, KIND=KIND(Ro))
            Vol = 0.0
         END IF

         !       avoid underflow
         IF (Ro < 1.0E-10) Ro = 0.0

         IF ((abs(Ro)) <= 0.0) THEN
            !       no total outflow, so no exit outflow
            DO j = 1, Nexits
               O(j) = 0.0
            END DO
         ELSE
            diff = REAL(Vol - v1, KIND=KIND(diff))
            IF (diff < 0.01 .AND. abs(v2 - v1) > 1000.0) THEN
               !         avoid underflow
               factr = 0.0
            ELSE IF (diff < 1.0E-7) THEN
               !         avoid underflow
               factr = 0.0
            ELSE
               !         interpolate values of individual outflow rates
               factr = (diff) / (v2 - v1)
            END IF
            DO j = 1, Nexits
               O(j) = od1(j) + (od2(j) - od1(j)) * factr
            END DO
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE solve


SUBROUTINE auxil(Hydrfg, Ncols, Rchtab, Rowadd, Vol, Stcor, Len, Rchno, Messu, Msgfl, Datim, Sclu, &
      & Aux1fg, Hyecnt, Dep, Stage, Sarea, Avdep, Twid, Hrad)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute depth, stage, surface area, average depth, topwidth,
   !     and hydraulic radius.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Hydrfg
   INTEGER, INTENT(IN) :: Ncols
   REAL, INTENT(IN), DIMENSION(1000) :: Rchtab
   INTEGER, INTENT(IN) :: Rowadd
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Stcor
   REAL, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Aux1fg
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Hyecnt
   REAL, INTENT(INOUT) :: Dep
   REAL, INTENT(OUT) :: Stage
   REAL, INTENT(INOUT) :: Sarea
   REAL, INTENT(INOUT) :: Avdep
   REAL, INTENT(INOUT) :: Twid
   REAL, INTENT(OUT) :: Hrad

   !  + + + ARGUMENT DEFINITIONS + + +
   !     HYDRFG - flag indicating if using kinematic wave or dynamic
   !     NCOLS  - number of columns in ftable
   !     RCHTAB - ftable stored as a scaler
   !     ROWADD - address in scaler ftable of current row
   !     VOL    - volume of water in reach above bed
   !     STCOR  - stage correction factor
   !     LEN    - length of reach
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     DATIM  - date and time of day
   !     SCLU   - cluster containing error and warning message details
   !     AUX1FG - auxiliary calculation flag - 0: no calculation
   !                                 1: calc DEP,STAGE,AVDEP,TWID,HRAD,SAREA
   !                                    if VOL > 0
   !                                 2: calc same even if VOL = 0
   !     HYECNT - count of error messages for section HYDR
   !     DEP    - depth of reach at deepest point
   !     STAGE  - water stage at deepest point within reach
   !     SAREA  - surface area of reach
   !     AVDEP  - reach average depth (volume/surface area)
   !     TWID   - reach top width (surface area/length)
   !     HRAD   - hydraulic radius

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, b, c, dep1, dep2, dfrdep, frdep, rdep1, rdep2, sa1, sa2, vol1, vol2
   INTEGER :: count, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Vol > 0.0) THEN
      !       compute depth of flow -- start by evaluating
      !       coefficients for search using Newton's method
      !       manual eq (34,35)
      sa1 = Rchtab(Rowadd + 1)
      sa2 = Rchtab(Rowadd + 1 + Ncols)
      a = sa2 - sa1
      b = 2.0 * sa1
      vol1 = Rchtab(Rowadd + 2)
      vol2 = Rchtab(Rowadd + 2 + Ncols)
      c = REAL(-(Vol - vol1) / (vol2 - vol1) * (b + a), KIND=KIND(c))

      !       search using newton's method
      rdep2 = 0.5
      count = 0
      Loop_1_1: DO
         !       dountil (abs(rdep2 -rdep1) <.001)
         rdep1 = rdep2
         count = count + 1
         frdep = a * rdep1**2 + b * rdep1 + c
         dfrdep = 2.0 * a * rdep1 + b
         rdep2 = rdep1 - frdep / dfrdep

         IF (count > 100) THEN
            !           error -- no convergence
            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omstr(a)
            CALL omstr(b)
            CALL omstr(c)
            CALL omstr(rdep1)
            CALL omstr(rdep2)
            CALL omsti(count)
            sgrp = 4
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Hyecnt(4))
         END IF
         IF (abs(rdep2 - rdep1) < 0.001) THEN
            !       end dountil

            IF (rdep2 > 1.0 .OR. rdep2 < 0.0) THEN
               IF (Hydrfg == 1) THEN
                  !           error -- solution converged to point outside valid range
                  CALL omstd(Datim)
                  CALL omsti(Rchno)
                  CALL omstr(a)
                  CALL omstr(b)
                  CALL omstr(c)
                  CALL omstr(rdep1)
                  CALL omstr(rdep2)
                  CALL omsti(count)
                  sgrp = 5
                  CALL omsg(Messu, Msgfl, Sclu, sgrp, Hyecnt(5))
               END IF
            END IF

            !       depth, manual eq (36)
            dep1 = Rchtab(Rowadd)
            dep2 = Rchtab(Rowadd + Ncols)
            Dep = dep1 + rdep2 * (dep2 - dep1)

            !       surface area calculation, manual eq (38)
            Sarea = sa1 + a * rdep2

            !       average depth calculation, manual eq (39)
            Avdep = REAL(Vol / Sarea, KIND=KIND(Avdep))

            !       top-width calculation, manual eq (40)
            Twid = Sarea / Len

            !       hydraulic radius, manual eq (41)
            Hrad = (Avdep * Twid) / (2.0 * Avdep + Twid)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE IF (Aux1fg == 2) THEN
      !       DEP= RCHTAB(ROWADD)
      Sarea = Rchtab(Rowadd + 1)
      Avdep = 0.0
      Twid = Sarea / Len
      Hrad = 0.0
   ELSE
      !       no water
      Dep = 0.0
      Sarea = 0.0
      Avdep = 0.0
      Twid = 0.0
      Hrad = 0.0
   END IF

   !     stage calculation and output, manual eq (37)
   Stage = Dep + Stcor

END SUBROUTINE auxil


SUBROUTINE shear(Lkfg, Avdep, Avvel, Hrad, Db50, Akappa, Gam, Grav, Slope, Ustar, Tau)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate bed shear stress and shear velocity

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lkfg
   REAL, INTENT(IN) :: Avdep
   REAL, INTENT(IN) :: Avvel
   REAL, INTENT(IN) :: Hrad
   REAL, INTENT(IN) :: Db50
   REAL, INTENT(IN) :: Akappa
   REAL, INTENT(IN) :: Gam
   REAL, INTENT(IN) :: Grav
   REAL, INTENT(IN) :: Slope
   REAL, INTENT(INOUT) :: Ustar
   REAL, INTENT(OUT) :: Tau

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LKFG   - lake flag, 1:lake, 0:stream
   !     AVDEP  - reach average depth (volume/surface area)
   !     AVVEL  - reach average velocity (length*ro/volume)
   !     HRAD   - hydraulic radius
   !     DB50   - mean diameter of bed material
   !     AKAPPA - von karmen constant
   !     GAM    - density of water
   !     GRAV   - acceleration due to gravity
   !     SLOPE  - slope of reach
   !     USTAR  - bed shear velocity
   !     TAU    - bed shear stress

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Avdep <= 0.0) THEN
      !       water body is dry - values undefined
      Ustar = 0.0
      Tau = 0.0
      !       water in reach
   ELSE IF (Lkfg == 1) THEN
      !         use formula appropriate to a lake- from "hydraulics
      !         of sediment transport", by w.h. graf- eq.8.49, manual eq (42)
      Ustar = Avvel / (17.66 + (log10(Avdep / (96.5 * Db50))) * 2.3 / Akappa)
      !         manual eq (43)
      Tau = Gam * (Ustar**2) / Grav
   ELSE
      !         use formula appropriate to a river or stream, manual eq (44)
      Ustar = sqrt(Grav * Slope * Hrad)
      !         manual eq (45)
      Tau = Slope * Gam * Hrad
   END IF

END SUBROUTINE shear


SUBROUTINE hydacc(Frmrow, Torow)
   USE hspf_scratch_crhhd, ONLY: &
         hycf1, &
         hycf1c, &
         hycf2, &
         hycf2c, &
         hyif, &
         hyifc, &
         hyircf, &
         irexit, &
         mxcat, &
         ncats, &
         nexits, &
         pevfp, &
         potev
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in module group HYDR for printout.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !     + + + HISTORY + + +
   !     2005  BRB added potential et to output summaries

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     total inflow flux
   HYif(Torow) = HYif(Torow) + HYif(Frmrow)

   !       category inflow
   IF (NCats > 0) CALL accvec(MXCAT, HYifc(1, Frmrow), HYifc(1, Torow))

   !     precip,evap,and outflow
   i = 3
   CALL accvec(i, HYcf1(1, Frmrow), HYcf1(1, Torow))

   !       category outflow
   IF (NCats > 0) CALL accvec(MXCAT, HYcf1c(1, Frmrow), HYcf1c(1, Torow))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      CALL accvec(NExits, HYcf2(1, Frmrow), HYcf2(1, Torow))
      IF (NCats > 0) THEN
         !         category outflow
         DO i = 1, NCats
            CALL accvec(NExits, HYcf2c(1, i, Frmrow), HYcf2c(1, i, Torow))
         END DO
      END IF
   END IF

   !       potential et
   IF (PEvfp > 0) POtev(Torow) = POtev(Torow) + POtev(Frmrow)

   IF (IRexit >= 1) THEN
      !       reset irrigation withdrawal for next interval
      i = 2
      CALL accvec(i, HYircf(1, Frmrow), HYircf(1, Torow))
   END IF

END SUBROUTINE hydacc


SUBROUTINE hydprt(Unitfg, Lev, Printu, Binu)
   USE hspf_category_state, ONLY: &
         catnam, &
         cattag
   USE hspf_scratch_crhhd, ONLY: &
         aux1fg, &
         aux2fg, &
         aux3fg, &
         avsect, &
         avvel, &
         bflag, &
         bunit, &
         co, &
         cro, &
         cvol, &
         datim, &
         hycf1, &
         hycf1c, &
         hycf2, &
         hycf2c, &
         hyif, &
         hyifc, &
         hyircf, &
         hyst, &
         hywcnt, &
         irexit, &
         messu, &
         msgfl, &
         mxcat, &
         mxexit, &
         ncats, &
         nexits, &
         o, &
         pevfp, &
         pflag, &
         potev, &
         prevol, &
         rchno, &
         ro, &
         sarea, &
         tau, &
         ustar, &
         uunits, &
         volume
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     materials balance and print out results.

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +
   !     LASTOP - last operation printed

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, ic, ix, jlen, rlen, tlen, tpos
   REAL :: afacta, l2fact, lfacta, lfactb, pavsec, pavvel, piflx, ppotev, pro, psarea, ptau, &
         & pustar, pvol, pvols, sfacta, tfacta, vfacta, vfactb, voldif, volin
   REAL, DIMENSION(21 + (2 * MXEXIT) + (4 * MXCAT) + (2 * MXCAT * MXEXIT)) :: aprint
   CHARACTER(10), DIMENSION(MXCAT, MXEXIT + 2) :: ccflx
   CHARACTER(10), DIMENSION(3) :: ccflx1, cirflx
   CHARACTER(10), DIMENSION(MXEXIT) :: ccflx2, cstat2
   CHARACTER(10), DIMENSION(MXCAT, 2) :: ccst
   CHARACTER(10), DIMENSION(MXEXIT, MXCAT) :: ccst2
   CHARACTER(256), ALLOCATABLE, DIMENSION(:) :: chead
   INTEGER, DIMENSION(21 + (2 * MXEXIT) + (4 * MXCAT) + (2 * MXCAT * MXEXIT)) :: clen
   CHARACTER(10), DIMENSION(5) :: cstat
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(MXCAT, MXEXIT + 2) :: pcflx
   REAL, DIMENSION(3) :: pcflx1, pirflx
   REAL, DIMENSION(MXEXIT) :: pcflx2, po
   REAL, DIMENSION(MXCAT, 2) :: pcst
   REAL, DIMENSION(MXEXIT, MXCAT) :: pcst2
   REAL, DIMENSION(5) :: pstat
   CHARACTER(1), DIMENSION(132) :: tbuf1
   CHARACTER(132) :: tbuff
   CHARACTER(8) :: unitid

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuff, tbuf1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, intchr, rhtstr, trnvec

   !     + + + HISTORY + + +
   !     2005  BRB added potential et to output summaries
   !     2011  THJ added exit-by-exit outflow rate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Note: local arrays have same dimensions as corresponding arrays in
   !           osv, except for dropping of dimension lev, where applicable

   ALLOCATE(chead(21 + (2 * MXEXIT) + (4 * MXCAT) + (2 * MXCAT * MXEXIT)))

   i0 = 0
   i1 = 1
   i2 = 2

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat(1) = "DEP"
   cstat(2) = "STAGE"
   cstat(3) = "AVDEP"
   cstat(4) = "TWID"
   cstat(5) = "HRAD"
   DO ic = 1, NCats
      ccst(ic, 1) = "CVOL-"
      ccst(ic, 1) = trim(ccst(ic, 1)) // CAttag(ic)
      ccst(ic, 2) = "CRO-"
      ccst(ic, 2) = trim(ccst(ic, 2)) // CAttag(ic)
      IF (NExits > 1) THEN
         DO ix = 1, NExits
            ccst2(ix, ic) = "CO-"
            CALL intchr(ix, i2, i1, jlen, cstr)
            DO i = 1, jlen
               ccst2(ix, ic) = trim(ccst2(ix, ic)) // cstr(i)
            END DO
            ccst2(ix, ic) = trim(ccst2(ix, ic)) // "-" // CAttag(ic)
         END DO
      END IF
   END DO
   ccflx1(1) = "PRSUPY"
   ccflx1(2) = "VOLEV"
   ccflx1(3) = "ROVOL"
   DO ix = 1, NExits
      CALL intchr(ix, i2, i1, jlen, cstr)
      ccflx2(ix) = "OVOL-"
      cstat2(ix) = "O-"
      DO i = 1, jlen
         ccflx2(ix) = trim(ccflx2(ix)) // cstr(i)
         cstat2(ix) = trim(cstat2(ix)) // cstr(i)
      END DO
   END DO
   DO ic = 1, NCats
      ccflx(ic, 1) = "CIVOL-"
      ccflx(ic, 1) = trim(ccflx(ic, 1)) // CAttag(ic)
      ccflx(ic, 2) = "CROVOL-"
      ccflx(ic, 2) = trim(ccflx(ic, 2)) // CAttag(ic)
      DO ix = 1, NExits
         ccflx(ic, ix + 2) = "COVOL-"
         CALL intchr(ix, i2, i1, jlen, cstr)
         DO i = 1, jlen
            ccflx(ic, ix + 2) = trim(ccflx(ic, ix + 2)) // cstr(i)
         END DO
         ccflx(ic, ix + 2) = trim(ccflx(ic, ix + 2)) // "-" // CAttag(ic)
      END DO
   END DO
   cirflx(1) = "RIRDEM"
   cirflx(2) = "RIRWDL"
   cirflx(3) = "RIRSHT"

   !     dimensionless variables do not need to be converted
   !     assign values to parameters used for conversion from internal to
   !     external units
   IF (Unitfg == 1) THEN
      !       printout is in english units
      IF (UUnits == 1) THEN
         !         english to english
         vfacta = 2.295684E-05
         vfactb = 0.0
         lfacta = 1.0
         lfactb = 0.0
         l2fact = 12.0
         afacta = 2.295684E-05
         sfacta = 1.0
         tfacta = 1.0
      ELSE
         !         metric to english
         vfacta = 8.12E-04
         vfactb = 0.0
         lfacta = 3.28
         lfactb = 0.0
         l2fact = 39.37
         afacta = 2.47E-04
         sfacta = 10.76
         tfacta = 0.2048
      END IF
      !       printout is in metric system
   ELSE IF (UUnits == 1) THEN
      !         english to metric
      vfacta = 2.83E-08
      vfactb = 0.0
      lfacta = 0.305
      lfactb = 0.0
      l2fact = 304.8
      afacta = 9.29E-06
      sfacta = 9.29E-02
      tfacta = 4.883
   ELSE
      !         metric to metric
      vfacta = 1.0E-06
      vfactb = 0.0
      lfacta = 1.0
      lfactb = 0.0
      l2fact = 1000.0
      afacta = 1.0E-04
      sfacta = 1.0
      tfacta = 1.0
   END IF
   !     convert variables to external units

   !     rchres-wide variables - state variables and storages
   pvol = REAL(VOlume(1) * vfacta, KIND=KIND(pvol))
   pvols = REAL(PRevol(Lev - 1) * vfacta, KIND=KIND(pvols))
   pro = RO * sfacta * lfacta
   IF (NExits > 1) THEN
      DO ix = 1, NExits
         po(ix) = O(ix) * sfacta * lfacta
      END DO
   END IF

   IF (AUx1fg >= 1) THEN
      i = 5
      CALL trnvec(i, HYst(1), lfacta, lfactb, pstat(1))
      psarea = SArea * afacta

      IF (AUx2fg == 1) THEN
         pavvel = AVvel * lfacta
         pavsec = AVsect * sfacta

         IF (AUx3fg == 1) THEN
            pustar = UStar * lfacta
            ptau = TAu * tfacta
         END IF
      END IF
   END IF

   !     inflow fluxes
   piflx = HYif(Lev) * vfacta

   !     computed fluxes - prec, evap, outflow
   i = 3
   CALL trnvec(i, HYcf1(1, Lev), vfacta, vfactb, pcflx1(1))

   IF (NExits > 1) CALL trnvec(NExits, HYcf2(1, Lev), vfacta, vfactb, pcflx2(1))

   IF (NCats >= 1) THEN
      !       calculate printout category variables
      DO ic = 1, NCats
         !         category volume
         pcst(ic, 1) = REAL(CVol(ic) * vfacta, KIND=KIND(pcst(ic, 1)))
         !         category outflow rate
         pcst(ic, 2) = CRo(ic) * sfacta * lfacta
         IF (NExits > 1) THEN
            !           category outflow rate by exit
            DO ix = 1, NExits
               pcst2(ix, ic) = CO(ix, ic) * sfacta * lfacta
            END DO
         END IF
         !         category inflow flux
         pcflx(ic, 1) = HYifc(ic, Lev) * vfacta
         !         category total outflow flux
         pcflx(ic, 2) = HYcf1c(ic, Lev) * vfacta
         IF (NExits > 1) THEN
            !           category exit outflow flux
            DO ix = 1, NExits
               pcflx(ic, 2 + ix) = HYcf2c(ix, ic, Lev) * vfacta
            END DO
         END IF
      END DO
   END IF

   !       potential et (input timeseries)
   IF (PEvfp > 0) ppotev = POtev(Lev) * l2fact

   IF (IRexit >= 1) THEN
      !       irrigation fluxes
      pirflx(1) = HYircf(1, Lev) * vfacta + vfactb
      pirflx(3) = HYircf(2, Lev) * vfacta + vfactb
      IF (NExits > 1) THEN
         !         use corresponding value of ovol
         pirflx(2) = pcflx2(IRexit)
      ELSE IF (IRexit == 1) THEN
         !         use rovol
         pirflx(2) = pcflx1(3)
      ELSE
         !         no withdrawals
         pirflx(2) = 0.0
      END IF
   END IF

   !     write to unit PRINTU
   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** HYDR ***")

      !       initialize output array
      tbuff = " "
      rlen = 9
      tlen = rlen + 1
      tpos = 32
   END IF

   IF (AUx1fg < 1) THEN
      !       no aux flags on
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99016)
         99016 FORMAT(/, "   STATE VARIABLES", 20X, "VOL   OUTFLOW")
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99017)
            99017 FORMAT("     ENTIRE REACH:", 18X, "AC-FT     FT3/S")
         ELSE
            !           metric units
            WRITE(Printu, 99018)
            99018 FORMAT("     ENTIRE REACH:", 20X, "MM3      M3/S")
         END IF
         !         build output buffer
         WRITE(tbuff(tpos:tpos + rlen), 99005) pvol
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         !         compile values for direct access printout
         acnt = acnt + 1
         aprint(acnt) = pvol
         chead(acnt) = "VOL"
         clen(acnt) = 3
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pro
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pro
         chead(acnt) = "RO"
         clen(acnt) = 2
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF
      !       first aux flag on
   ELSE IF (AUx2fg/=1) THEN
      !         only flag one on
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99013)
         99013 FORMAT(/, "   STATE VARIABLES", 18X, "  VOL       DEP     STAGE", &
               &"     AVDEP      TWID      HRAD     SAREA   OUTFLOW")
         IF (Unitfg == 1) THEN
            !             english units
            WRITE(Printu, 99014)
            99014 FORMAT("     ENTIRE REACH:", 18X, "AC-FT        FT        FT", &
                  &"        FT        FT        FT     ACRES     FT3/S")
         ELSE
            !             metric units
            WRITE(Printu, 99015)
            99015 FORMAT("     ENTIRE REACH:", 18X, "  MM3         M         M", &
                  &"         M         M         M        HA      M3/S")
         END IF
         !           build output buffer
         WRITE(tbuff(tpos:tpos + rlen), 99005) pvol
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         !           compile values for direct access printout
         acnt = acnt + 1
         aprint(acnt) = pvol
         chead(acnt) = "VOL"
         clen(acnt) = 3
      END IF
      DO i = 1, 5
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + rlen + 1
            WRITE(tbuff(tpos:tpos + rlen), 99005) pstat(i)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = cstat(i)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END DO
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) psarea
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = psarea
         chead(acnt) = "SAREA"
         clen(acnt) = 5
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pro
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pro
         chead(acnt) = "RO"
         clen(acnt) = 2
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF
      !         first and second aux flag on
   ELSE IF (AUx3fg == 1) THEN
      !           all flags on - max output
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99002)
         99002 FORMAT(/, "   STATE VARIABLES", 18X, "  VOL       DEP     STAGE", &
               &"     AVDEP      TWID      HRAD     SAREA     AVVEL", "    AVSECT")
         IF (Unitfg == 1) THEN
            !               english units
            WRITE(Printu, 99003)
            99003 FORMAT("     ENTIRE REACH:", 18X, "AC-FT        FT        FT", &
                  &"        FT        FT        FT     ACRES      FT/S", "       FT2")
         ELSE
            !               metric units
            WRITE(Printu, 99004)
            99004 FORMAT("     ENTIRE REACH:", 18X, "  MM3         M         M", &
                  &"         M         M         M        HA       M/S", "        M2")
         END IF
         !             build output buffer
         WRITE(tbuff(tpos:tpos + rlen), 99005) pvol
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         !             compile values for direct access printout
         acnt = acnt + 1
         aprint(acnt) = pvol
         chead(acnt) = "VOL"
         clen(acnt) = 3
      END IF
      DO i = 1, 5
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + rlen + 1
            WRITE(tbuff(tpos:tpos + rlen), 99005) pstat(i)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = cstat(i)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END DO
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) psarea
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = psarea
         chead(acnt) = "SAREA"
         clen(acnt) = 5
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pavvel
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pavvel
         chead(acnt) = "AVVEL"
         clen(acnt) = 5
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pavsec
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pavsec
         chead(acnt) = "AVSECT"
         clen(acnt) = 6
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF

      !           second line of output
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99007)
         99007 FORMAT(/, 35X, " USTAR       TAU   OUTFLOW")
         IF (Unitfg == 1) THEN
            !               english units
            WRITE(Printu, 99008)
            99008 FORMAT(35X, "  FT/S    LB/FT2     FT3/S")
         ELSE
            !               metric units
            WRITE(Printu, 99009)
            99009 FORMAT(35X, "   M/S     KG/M2      M3/S")
         END IF
         !             build output buffer for second buffer
         tbuff = " "
         tpos = 32
         WRITE(tbuff(tpos:tpos + rlen), 99005) pustar
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pustar
         chead(acnt) = "USTAR"
         clen(acnt) = 5
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) ptau
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = ptau
         chead(acnt) = "TAU"
         clen(acnt) = 3
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pro
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pro
         chead(acnt) = "RO"
         clen(acnt) = 2
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF
   ELSE
      !           only flags one and two on
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99010)
         99010 FORMAT(/, "   STATE VARIABLES", 18X, "  VOL       DEP     STAGE", &
               &"     AVDEP      TWID      HRAD     SAREA     AVVEL", "    AVSECT   OUTFLOW")
         IF (Unitfg == 1) THEN
            !               english units
            WRITE(Printu, 99011)
            99011 FORMAT("     ENTIRE REACH:", 18X, "AC-FT        FT        FT", &
                  &"        FT        FT        FT     ACRES      FT/S", "       FT2     FT3/S")
         ELSE
            !               metric units
            WRITE(Printu, 99012)
            99012 FORMAT("     ENTIRE REACH:", 18X, "  MM3         M         M", &
                  &"         M         M         M        HA       M/S", "        M2      M3/S")
         END IF
         !             build output buffer
         WRITE(tbuff(tpos:tpos + rlen), 99005) pvol
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         !             compile values for direct access printout
         acnt = acnt + 1
         aprint(acnt) = pvol
         chead(acnt) = "VOL"
         clen(acnt) = 3
      END IF
      DO i = 1, 5
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + rlen + 1
            WRITE(tbuff(tpos:tpos + rlen), 99005) pstat(i)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = cstat(i)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END DO
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) psarea
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = psarea
         chead(acnt) = "SAREA"
         clen(acnt) = 5
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pavvel
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pavvel
         chead(acnt) = "AVVEL"
         clen(acnt) = 5
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pavsec
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pavsec
         chead(acnt) = "AVSECT"
         clen(acnt) = 6
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pro
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pro
         chead(acnt) = "RO"
         clen(acnt) = 2
      END IF
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF
   END IF

   IF (NCats >= 1) THEN
      !       category state variable output
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99019)
         99019 FORMAT(/, "       BY CATEGORY:", 17X, " CVOL       CRO")
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99020)
            99020 FORMAT("                   ", 17X, "AC-FT     FT3/S")
         ELSE
            !           metric units
            WRITE(Printu, 99021)
            99021 FORMAT("                   ", 17X, "  MM3      M3/S")
         END IF
      END IF
      DO ic = 1, NCats
         !         first volume, then flow
         !         build output buffer
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tbuff = " "
            tbuff(8:25) = CAtnam(ic)
            tpos = 32
            WRITE(tbuff(tpos:tpos + rlen), 99005) pcst(ic, 1)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pcst(ic, 1)
            chead(acnt) = ccst(ic, 1)
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            !           outflow
            tpos = tpos + 10
            WRITE(tbuff(tpos:tpos + rlen), 99005) pcst(ic, 2)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pcst(ic, 2)
            chead(acnt) = ccst(ic, 2)
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + rlen
            WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
         END IF
      END DO
   END IF

   IF (NExits > 1) THEN
      !       print outflow rate by exit
      DO ix = 1, NExits
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            IF (ix == 1) THEN
               tbuff = " "
               tpos = 22
            END IF
            tpos = tpos + rlen + 1
            WRITE(tbuff(tpos:tpos + rlen), 99005) po(ix)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = po(ix)
            chead(acnt) = cstat2(ix)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END DO
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99022)(ix, ix = 1, NExits)
            99022 FORMAT(/, "     OUTFLOW BY EXIT (FT3/S)", 3X, 5I10)
         ELSE
            !           metric units
            WRITE(Printu, 99023)(ix, ix = 1, NExits)
            99023 FORMAT(/, "     OUTFLOW BY EXIT (M3/S)", 4X, 5I10)
         END IF
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF
      IF (NCats >= 1) THEN
         !         category state variable output
         IF (Printu > 0 .AND. PFlag(1) <= Lev) WRITE(Printu, 99024)
         DO ic = 1, NCats
            !           build output buffer
            IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
               tbuff = " "
               tbuff(8:25) = CAtnam(ic)
               tpos = 32
            END IF
            DO ix = 1, NExits
               IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
                  WRITE(tbuff(tpos:tpos + rlen), 99005) pcst2(ix, ic)
                  CALL rhtstr(tlen, tbuf1(tpos))
                  tpos = tpos + rlen + 1
               END IF
               IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
                  acnt = acnt + 1
                  aprint(acnt) = pcst2(ix, ic)
                  chead(acnt) = ccst2(ix, ic)
                  clen(acnt) = len_trim(chead(acnt))
               END IF
            END DO
            IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
               tpos = tpos - 1
               WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
            END IF
         END DO
      END IF
   END IF

   !     flux output
   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      IF (NExits > 1) THEN
         !         output for each exit
         WRITE(Printu, 99025)
         99025 FORMAT(/, "   FLUXES                           TOTAL    PRECIP", &
               &"      EVAP     TOTAL    INDIVIDUAL GATE OUTFLOWS")

         WRITE(Printu, 99026)(ix, ix = 1, NExits)
         99026 FORMAT("                                   INFLOW          ", &
               "      LOSS   OUTFLOW", &
               & 5I10)
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99027)
            99027 FORMAT("     VOLUMES  (AC-FT)                IVOL    PRSUPY", &
                  &"     VOLEV     ROVOL                OVOL")
         ELSE
            !           metric units
            WRITE(Printu, 99028)
            99028 FORMAT("     VOLUMES  (MM3)                  IVOL    PRSUPY", &
                  &"     VOLEV     ROVOL                OVOL")
         END IF
      ELSE
         !         just total output
         WRITE(Printu, 99029)
         99029 FORMAT(/, "   FLUXES                           TOTAL    PRECIP", &
               "      EVAP     TOTAL")
         WRITE(Printu, 99030)
         99030 FORMAT("     ENTIRE REACH:                 INFLOW          ", &
               "      LOSS   OUTFLOW")
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99031)
            99031 FORMAT("       VOLUMES  (AC-FT)              IVOL    PRSUPY", &
                  "     VOLEV     ROVOL")
         ELSE
            !           metric units
            WRITE(Printu, 99032)
            99032 FORMAT("       VOLUMES  (MM3)                IVOL    PRSUPY", &
                  "     VOLEV     ROVOL")
         END IF
      END IF
   END IF

   !     build output buffer
   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      !       initialize output array
      tbuff = " "
      tpos = 32
      WRITE(tbuff(tpos:tpos + rlen), 99005) piflx
      CALL rhtstr(tlen, tbuf1(tpos))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = piflx
      chead(acnt) = "IVOL"
      clen(acnt) = 4
   END IF
   DO i = 1, 3
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         tpos = tpos + rlen + 1
         WRITE(tbuff(tpos:tpos + rlen), 99005) pcflx1(i)
         CALL rhtstr(tlen, tbuf1(tpos))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pcflx1(i)
         chead(acnt) = ccflx1(i)
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END DO
   IF (NExits > 1) THEN
      !       print outflow volume by exit
      DO ix = 1, NExits
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + rlen + 1
            WRITE(tbuff(tpos:tpos + rlen), 99005) pcflx2(ix)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pcflx2(ix)
            chead(acnt) = ccflx2(ix)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END DO
   END IF
   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      tpos = tpos + rlen
      WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
   END IF

   IF (NCats >= 1) THEN
      !       category flux output
      IF (Printu > 0 .AND. PFlag(1) <= Lev) WRITE(Printu, 99024)
      DO ic = 1, NCats
         !         first inflow, then outflow
         !         build output buffer
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tbuff = " "
            tbuff(8:25) = CAtnam(ic)
            tpos = 32
            WRITE(tbuff(tpos:tpos + rlen), 99005) pcflx(ic, 1)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pcflx(ic, 1)
            chead(acnt) = ccflx(ic, 1)
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + 3 * (rlen + 1)
            WRITE(tbuff(tpos:tpos + rlen), 99005) pcflx(ic, 2)
            CALL rhtstr(tlen, tbuf1(tpos))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pcflx(ic, 2)
            chead(acnt) = ccflx(ic, 2)
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (NExits > 1) THEN
            !           print category outflows by exit
            DO ix = 1, NExits
               IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
                  tpos = tpos + rlen + 1
                  WRITE(tbuff(tpos:tpos + rlen), 99005) pcflx(ic, 2 + ix)
                  CALL rhtstr(tlen, tbuf1(tpos))
               END IF
               IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
                  acnt = acnt + 1
                  aprint(acnt) = pcflx(ic, 2 + ix)
                  chead(acnt) = ccflx(ic, 2 + ix)
                  clen(acnt) = len_trim(chead(acnt))
               END IF
            END DO
         END IF
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            tpos = tpos + rlen
            WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
         END IF
      END DO
   END IF

   IF (PEvfp > 0) THEN
      !       potential et
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99033)
            99033 FORMAT(/, "     POTENTIAL ET (IN)              POTEV")
         ELSE
            !           metric units
            WRITE(Printu, 99034)
            99034 FORMAT(/, "     POTENTIAL ET (MM)              POTEV")
         END IF
         tbuff = " "
         tpos = 32
         WRITE(tbuff(tpos:tpos + rlen), 99005) ppotev
         CALL rhtstr(tlen, tbuf1(tpos))
         tpos = tpos + rlen
         WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = ppotev
         chead(acnt) = "POTEV"
         clen(acnt) = 5
      END IF
   END IF

   IF (IRexit >= 1) THEN
      !       irrigation fluxes
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         IF (Unitfg == 1) THEN
            !           english units
            WRITE(Printu, 99035)
            99035 FORMAT(/, "     IRRIGATION (AC-FT)            RIRDEM    RIRWDL", "    RIRSHT")
         ELSE
            !           metric units
            WRITE(Printu, 99036)
            99036 FORMAT(/, "     IRRIGATION (MM3)              RIRDEM    RIRWDL", "    RIRSHT")
         END IF
         tbuff = " "
         tpos = 32
      END IF
      !       build output buffer
      DO i = 1, 3
         IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
            WRITE(tbuff(tpos:tpos + rlen), 99005) pirflx(i)
            CALL rhtstr(tlen, tbuf1(tpos))
            tpos = tpos + rlen + 1
         END IF
         IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pirflx(i)
            chead(acnt) = cirflx(i)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END DO
      IF (Printu > 0 .AND. PFlag(1) <= Lev) WRITE(Printu, 99006)(tbuf1(i), i = 1, tpos)
   END IF

   !     material balance
   IF (Unitfg == 1) THEN
      !       english
      unitid = "   AC-FT"
   ELSE
      !       metric
      unitid = "     MM3"
   END IF
   !     total volume entering RCHRES
   volin = piflx + pcflx1(1)
   !     calculate net volume of water entering RCHRES
   voldif = volin - (pcflx1(2) + pcflx1(3))

   i = 3
   CALL balchk(i, RChno, DAtim, MEssu, Printu, MSgfl, pvols, pvol, volin, voldif, unitid, i1, &
         & HYwcnt(2))

   IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(1) > 0) THEN
         !         at start of run, write the header
         !          WRITE (BINU) I0,'RCHRES  ',RCHNO,'HYDR    ',
         !     1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "HYDR    ", acnt, clen, chead)
         !           set bflag to negative to not write headers anymore
         IF (BUnit(2) <= 0 .OR. Binu == BUnit(2)) BFlag(1) = -BFlag(1)
      END IF
      !        WRITE (BINU) I1,'RCHRES  ',RCHNO,'HYDR    ',UNITFG,
      !     1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "HYDR    ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99005 FORMAT(1PG10.3)
   99006 FORMAT(132A1)
   99024 FORMAT("       BY CATEGORY:")

END SUBROUTINE hydprt


SUBROUTINE hydrrb
   USE hspf_scratch_crhhd, ONLY: &
         civol, &
         covfp, &
         covol, &
         crovfp, &
         crovol, &
         dwwqfg, &
         hycf1, &
         hycf1x, &
         hydrfg, &
         irexit, &
         ivl1, &
         ivol, &
         ncats, &
         nexits, &
         ovfp, &
         ovol, &
         rccvfp, &
         rcvfp, &
         rirdem, &
         rirdmx, &
         rirsht, &
         rirshx, &
         rodwwq, &
         rowqfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     mean valued timeseries from section HYDR

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ic, ix

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 3
      !         1:prsupy, 2:volev, 3:rovol
      IF (HYcf1x(i) > 0) PAd(HYcf1x(i) + IVl1) = HYcf1(i, 1)
   END DO

   !       inflow
   IF (RCvfp > 0) PAd(RCvfp + IVl1) = IVol

   IF (NExits > 1) THEN
      !       quantities belonging each exit
      DO ix = 1, NExits
         !           exit outflow
         IF (OVfp(ix) > 0) PAd(OVfp(ix) + IVl1) = OVol(ix)
      END DO
   END IF

   IF (NCats >= 1) THEN
      !       might have category timeseries to output
      DO ic = 1, NCats
         !           category outflow
         IF (CRovfp(ic) > 0) PAd(CRovfp(ic) + IVl1) = CRovol(ic)
         !           category inflow
         IF (RCcvfp(ic) > 0) PAd(RCcvfp(ic) + IVl1) = CIvol(ic)
         IF (NExits > 1) THEN
            !           quantities belonging each exit
            DO ix = 1, NExits
               !               category-exit outflow
               IF (COvfp(ix, ic) > 0) PAd(COvfp(ix, ic) + IVl1) = COvol(ix, ic)
            END DO
         END IF
      END DO
   END IF

   IF (IRexit >= 1) THEN
      !       irrigation fluxes
      !         irrigation demand
      IF (RIrdmx > 0) PAd(RIrdmx + IVl1) = RIrdem
      !         irrigation shortfall
      IF (RIrshx > 0) PAd(RIrshx + IVl1) = RIrsht
   END IF

   IF (HYdrfg == 2) THEN
      !       dynamic wave routing is on
      IF (DWwqfg > 0) THEN
         !           dynamic wave water quality output
         !            write(messu,*) 'to pad DWROUT: RODWWQ',RODWWQ
         !            write(messu,*) 'to pad DWROUT: ROWQFP',ROWQFP
         !            write(messu,*) 'to pad DWROUT: IDWFP',IDWFP(1)
         IF (ROwqfp > 0) PAd(ROwqfp + IVl1) = ROdwwq
      END IF
   END IF

END SUBROUTINE hydrrb


SUBROUTINE hydrrp
   USE hspf_scratch_crhhd, ONLY: &
         avsect, &
         avsfp, &
         avvel, &
         avvfp, &
         cdfvfp, &
         cdfvol, &
         co, &
         cofp, &
         cro, &
         crofp, &
         cvol, &
         cvolfp, &
         hyst, &
         hystx, &
         ivl1, &
         ncats, &
         nexits, &
         o, &
         ofp, &
         ro, &
         rofp, &
         safp, &
         sarea, &
         tau, &
         taufp, &
         ustar, &
         ustfp, &
         vol, &
         volfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     point valued timeseries from section HYDR

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ic, ix

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       volume of water
   IF (VOlfp > 0) PAd(VOlfp + IVl1) = REAL(VOl, KIND=KIND(PAd(VOlfp + IVl1)))

   DO i = 1, 5
      !         1:dep,2:stage,3:avdep,4:twid,5:hydraulic radius
      IF (HYstx(i) > 0) PAd(HYstx(i) + IVl1) = HYst(i)
   END DO

   !       surface area
   IF (SAfp > 0) PAd(SAfp + IVl1) = SArea

   !       average velocity
   IF (AVvfp > 0) PAd(AVvfp + IVl1) = AVvel

   !       ave cross sectional area
   IF (AVsfp > 0) PAd(AVsfp + IVl1) = AVsect

   !       shear velocity
   IF (UStfp > 0) PAd(UStfp + IVl1) = UStar

   !       bed shear stress
   IF (TAufp > 0) PAd(TAufp + IVl1) = TAu

   !       total rate of outflow
   IF (ROfp > 0) PAd(ROfp + IVl1) = RO

   IF (NExits > 1) THEN
      !       quantities belonging to each exit
      DO ix = 1, NExits
         !           rate of outflow by exit
         IF (OFp(ix) > 0) PAd(OFp(ix) + IVl1) = O(ix)
      END DO
   END IF

   IF (NCats >= 1) THEN
      !       might have category timeseries to output
      DO ic = 1, NCats
         !           volume of water in category
         IF (CVolfp(ic) > 0) PAd(CVolfp(ic) + IVl1) = REAL(CVol(ic), &
               & KIND=KIND(PAd(CVolfp(ic) + IVl1)))
         !           rate of outflow from category
         IF (CRofp(ic) > 0) PAd(CRofp(ic) + IVl1) = CRo(ic)
         DO ix = 1, NExits
            IF (NExits > 1) THEN
               !             quantities belonging to each exit
               !               rate of outflow from exit-category
               IF (COfp(ix, ic) > 0) PAd(COfp(ix, ic) + IVl1) = CO(ix, ic)
            END IF
            !             cumulative deficit
            IF (CDfvfp(ix, ic) > 0) PAd(CDfvfp(ix, ic) + IVl1) = CDfvol(ix, ic)
         END DO
      END DO
   END IF

END SUBROUTINE hydrrp


SUBROUTINE hydrst(Lev)
   USE hspf_scratch_crhhd, ONLY: &
         hycf1, &
         hycf1c, &
         hycf2, &
         hycf2c, &
         hyif, &
         hyifc, &
         hyircf, &
         irexit, &
         mxcat, &
         ncats, &
         nexits, &
         potev, &
         prevol, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for module section HYDR.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !     + + + HISTORY + + +
   !     2005  BRB added potential et to output summaries

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     inflow flux
   HYif(Lev) = 0.0
   !     other fluxes - 1:prsupy, 2:volev, 3:rovol
   i = 3
   CALL setvec(i, 0.0, HYcf1(1, Lev))
   !     category inflow flux
   CALL setvec(MXCAT, 0.0, HYifc(1, Lev))

   !       category outflow flux
   IF (NCats > 0) CALL setvec(MXCAT, 0.0, HYcf1c(1, Lev))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      CALL setvec(NExits, 0.0, HYcf2(1, Lev))
      IF (NCats > 0) THEN
         !         category outflow
         DO i = 1, NCats
            CALL setvec(NExits, 0.0, HYcf2c(1, i, Lev))
         END DO
      END IF
   END IF

   !     potential et
   POtev(Lev) = 0.0

   IF (IRexit >= 1) THEN
      !       irrigation fluxes
      i = 2
      CALL setvec(i, 0.0, HYircf(1, Lev))
   END IF

   !     keep present volume in state variable used for balance check
   PRevol(Lev - 1) = VOl

END SUBROUTINE hydrst


SUBROUTINE hyirst
   USE hspf_scratch_crhhd, ONLY: &
         rirdem, &
         rirsht, &
         rirwdl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset irrigation variables

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HYDR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   RIrdem = 0.0
   RIrsht = 0.0
   RIrwdl = 0.0

END SUBROUTINE hyirst
