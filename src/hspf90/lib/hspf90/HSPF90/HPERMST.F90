SUBROUTINE pmstla
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_cplms, ONLY: &
         cfinma, &
         frac, &
         lzsn, &
         messu, &
         mst, &
         mstpm, &
         pwatfg, &
         surs, &
         uunits, &
         uzsn, &
         uzsnm, &
         vuzfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section mstlay

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION MSTLAY1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, i2, i4
   INTEGER, DIMENSION(1) :: ival
   REAL, DIMENSION(8) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   IF (OUtlev > 1) THEN
      !       processing section message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION MSTLAY")
   END IF

   !     factor to convert water from inches to mass/area
   IF (UUnits == 1) THEN
      CFinma = 2.264E05
   ELSE
      CFinma = 2.54E05
   END IF

   IF (PWatfg == 0) THEN
      !       vuzfg obtained here from user's control input table-type vuzfg
      i2 = 79
      i4 = 1
      CALL itable(i2, i1, i4, UUnits, ival)
      VUzfg = ival(1)

      !       uzsn, lzsn and initial surface storages read in table-type uzsn-lzsn
      i2 = 80
      i4 = 3
      CALL rtable(i2, i1, i4, UUnits, rval)
      UZsn = rval(1)
      LZsn = rval(2)
      SUrs = rval(3)
      IF (VUzfg == 1) THEN
         !         table-type mon-uzsn
         i2 = 22
         i4 = 12
         CALL rtable(i2, i1, i4, UUnits, UZsnm)
      END IF
   END IF

   !     table-type mst-parm
   i2 = 81
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, MStpm)

   IF (OUtlev > 2) THEN
      !       processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " TOPSOIL MOISTURE STORAGES")
   END IF
   !     table-type mst-topstor
   i2 = 82
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, MSt)

   IF (OUtlev > 2) THEN
      !       processing message
      WRITE(MEssu, 99003)
      99003 FORMAT(/, " FRACTIONAL FLUXES THROUGH TOPSOIL ", "LAYERS")
   END IF

   !     table-type mst-topflx
   i2 = 83
   i4 = 5
   CALL rtable(i2, i1, i4, UUnits, FRac)

   !     process input for subsoil layers
   IF (OUtlev > 2) THEN
      !       processing message
      WRITE(MEssu, 99005)
      99005 FORMAT(/, " SUBSOIL MOISTURE STORAGES")
   END IF
   !     table-type mst-substor
   i2 = 84
   i4 = 2
   CALL rtable(i2, i1, i4, UUnits, MSt(4))

   IF (OUtlev > 2) THEN
      !       processing message
      WRITE(MEssu, 99006)
      99006 FORMAT(/, " FRACTIONAL FLUXES THROUGH SUBSOIL")
   END IF
   !     table-type mst-subflx
   i2 = 85
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, FRac(6))

   IF (OUtlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99004)
      99004 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION MSTLAY")
   END IF

END SUBROUTINE pmstla


SUBROUTINE mstlay
   USE hspf_scratch_cplms, ONLY: &
         agwi, &
         agwo, &
         agws, &
         agwsfp, &
         aifp, &
         aofp, &
         cfinma, &
         datim, &
         day, &
         dayfg, &
         frac, &
         ifwi, &
         ifwo, &
         ifws, &
         igifp, &
         igwi, &
         iifp, &
         inffp, &
         infil, &
         iofp, &
         isfp, &
         ivl1, &
         llpf, &
         lsno, &
         lzs, &
         lzsfp, &
         lzsn, &
         messu, &
         mon, &
         msgfl, &
         mst, &
         ndays, &
         nxtmon, &
         pcfp, &
         perc, &
         pwatfg, &
         slmpf, &
         sofp, &
         ssfp, &
         suri, &
         surifp, &
         suro, &
         surs, &
         surss, &
         ulpf, &
         uzi, &
         uzifp, &
         uzs, &
         uzsfp, &
         uzsn, &
         uzsnm, &
         vuzfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate the moisture storages and solute fluxes as
   !     fractions of stored material

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION MSTLAY2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, reqfg
   CHARACTER(6) :: opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"PERLND", "MSTLAY", "PWATER"/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, sublay, toplay

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (PWatfg == 0) THEN

      IF (DAyfg == 1) THEN
         !         it is the first interval of the day
         !           uzsn is allowed to vary throughout the year
         !           interpolate for the daily value
         !           linearly interpolate uzsn between two values from the
         !           monthly array uzsnm(12)
         !           uzsn does not vary throughout the year.
         !           uzsn value has been supplied by the run interpreter
         IF (VUzfg == 1) UZsn = dayval(UZsnm(MOn), UZsnm(NXtmon), DAy, NDays)
      END IF

      !       read time series supplied by pwater
      !THJ        SURO = PAD(SOFP+IVL1)
      reqfg = 3
      tsnam = "SURO  "
      CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUro)
      SUrss = SUrs
      !THJ        SURS = PAD(SSFP+IVL1)
      tsnam = "SURS  "
      CALL hreqts(SSfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUrs)
      !THJ        INFIL= PAD(INFFP+IVL1)
      tsnam = "INFIL "
      CALL hreqts(INffp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, INfil)
      !THJ        IFWI = PAD(IIFP+IVL1)
      tsnam = "IFWI  "
      CALL hreqts(IIfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, IFwi)
      !THJ        UZI  = PAD(UZIFP+IVL1)
      tsnam = "UZI   "
      CALL hreqts(UZifp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, UZi)
      !THJ        UZS  = PAD(UZSFP+IVL1)
      tsnam = "UZS   "
      CALL hreqts(UZsfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, UZs)
      !THJ        PERC = PAD(PCFP+IVL1)
      tsnam = "PERC  "
      CALL hreqts(PCfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, PErc)
      !THJ        IFWS = PAD(ISFP+IVL1)
      tsnam = "IFWS  "
      CALL hreqts(ISfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, IFws)
      !THJ        IFWO = PAD(IOFP+IVL1)
      tsnam = "IFWO  "
      CALL hreqts(IOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, IFwo)
      !THJ        SURI= PAD(SURIFP+IVL1)
      tsnam = "SURI  "
      CALL hreqts(SUrifp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUri)
      !THJ        LZS = PAD(LZSFP+IVL1)
      tsnam = "LZS   "
      CALL hreqts(LZsfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, LZs)
      !THJ        IGWI= PAD(IGIFP+IVL1)
      tsnam = "IGWI  "
      CALL hreqts(IGifp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, IGwi)
      !THJ        AGWI= PAD(AIFP+IVL1)
      tsnam = "AGWI  "
      CALL hreqts(AIfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AGwi)
      !THJ        AGWS= PAD(AGWSFP+IVL1)
      tsnam = "AGWS  "
      CALL hreqts(AGwsfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AGws)
      !THJ        AGWO= PAD(AOFP+IVL1)
      tsnam = "AGWO  "
      CALL hreqts(AOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AGwo)
      !       the above time series and uzsn are available
      !       from pwater
   END IF

   !     estimate for surface and upper layers
   CALL toplay(SUrss, SUri, CFinma, SUro, INfil, IFwi, UZi, SLmpf, UZs, ULpf, PErc, UZsn, IFws, &
         & IFwo, MSt, FRac)

   !     estimate for lower and groundwater layers
   CALL sublay(LZs, IGwi, AGwi, CFinma, LZsn, LLpf, AGws, AGwo, MSt, FRac)

END SUBROUTINE mstlay


SUBROUTINE mstlpt
   USE hspf_scratch_cplms, ONLY: &
         frac, &
         fracfp, &
         ivl1, &
         mst, &
         mstfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section MSTLAY.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION MSTLAY2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section mstlay
   DO j = 1, 5
      IF (MStfp(j) >= 1) PAd(MStfp(j) + IVl1) = MSt(j)
   END DO

   DO j = 1, 8
      IF (FRacfp(j) >= 1) PAd(FRacfp(j) + IVl1) = FRac(j)
   END DO

END SUBROUTINE mstlpt


!     4.2(1).15.2.8

SUBROUTINE mstprt(Lev, Printu, Agmaid, Mfacta, Mfactb, Unitfg, Binu)
   USE hspf_scratch_cplms, ONLY: &
         bflag, &
         datim, &
         frac, &
         lsno, &
         mst, &
         pflag
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quanities from internal to external units and print out
   !     results.  the array pstat2 has identical structure to mst

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   CHARACTER(8), INTENT(IN) :: Agmaid
   REAL, INTENT(IN) :: Mfacta
   REAL, INTENT(IN) :: Mfactb
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     AGMAID - ???
   !     MFACTA - ???
   !     MFACTB - ???
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION MSTLAY2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i5
   REAL, DIMENSION(13) :: aprint
   CHARACTER(8), DIMENSION(8) :: cfrac
   CHARACTER(256), DIMENSION(13) :: chead
   INTEGER, DIMENSION(13) :: clen
   CHARACTER(8), DIMENSION(5) :: cstat1
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(5) :: pstat1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i5 = 5

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat1(1) = "SMSTM"
   cstat1(2) = "UMSTM"
   cstat1(3) = "IMSTM"
   cstat1(4) = "LMSTM"
   cstat1(5) = "AMSTM"
   cfrac(1) = "FSO"
   cfrac(2) = "FSP"
   cfrac(3) = "FII"
   cfrac(4) = "FUP"
   cfrac(5) = "FIO"
   cfrac(6) = "FLP"
   cfrac(7) = "FLDP"
   cfrac(8) = "FAO"

   !     mstlay has no fluxes only state variables

   IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
      !       write heading to unit printu
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** MSTLAY ***")
      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES", 13X, "<--SURFACE LAYER--->", &
            &"<---UPPER LAYER----><----INTERFLOW-----><---LOWER LAYER---->", &
            &"<---GROUNDWATER---->")
      WRITE(Printu, 99003)
      99003 FORMAT(" ", 33X, "OUTFLOW    PERCOL  TO INTER    PERCOL", 10X, &
            &"   OUTFLOW      PERC DEEP PERC", 13X, "OUTFLOW")

      !       write fractions to unit printu
      WRITE(Printu, 99004)
      99004 FORMAT(" ", "    SOLUTE FRACTIONS", 17X, "FSO       FSP", 7X, "FII       FUP", 17X, &
            &"FIO       FLP      FLDP", 17X, "FAO")
      WRITE(Printu, 99005) FRac
      99005 FORMAT(" ", 30X, 4F10.4, 10X, 3F10.4, 10X, f10.4)

      WRITE(Printu, 99006) Agmaid
      99006 FORMAT(/, "     MOISTURE ", a8, 9X, 5(13X, "STORAGE"))
      WRITE(Printu, 99007)
      99007 FORMAT(" ", 45X, "SMSTM", 15X, "UMSTM", 15X, "IMSTM", 15X, "LMSTM", 15X, "AMSTM")
   END IF
   IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 8
         acnt = acnt + 1
         aprint(acnt) = FRac(i)
         chead(acnt) = cfrac(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     convert moisture storages to external units
   CALL trnvec(i5, MSt, Mfacta, Mfactb, pstat1)

   IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
      WRITE(Printu, 99008) pstat1
      99008 FORMAT(" ", 30X, 5(10X, f10.1))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pstat1(i)
         chead(acnt) = cstat1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(8) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'MSTLAY  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "MSTLAY  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(8) = -BFlag(8)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'MSTLAY  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "MSTLAY  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF

END SUBROUTINE mstprt


!     4.2(1).8.2

SUBROUTINE sublay(Lzs, Igwi, Agwi, Cfinma, Lzsn, Llpf, Agws, Agwo, Mst, Frac)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate the moisture and the fraction of solutes being
   !     transported in the subsurface layers (lower layer and
   !     groundwater layer)

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Lzs
   REAL, INTENT(IN) :: Igwi
   REAL, INTENT(IN) :: Agwi
   REAL, INTENT(IN) :: Cfinma
   REAL, INTENT(IN) :: Lzsn
   REAL, INTENT(IN) :: Llpf
   REAL, INTENT(IN) :: Agws
   REAL, INTENT(IN) :: Agwo
   REAL, INTENT(OUT), DIMENSION(5) :: Mst
   REAL, INTENT(OUT), DIMENSION(8) :: Frac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LZS    - ???
   !     IGWI   - ???
   !     AGWI   - ???
   !     CFINMA - ???
   !     LZSN   - ???
   !     LLPF   - ???
   !     AGWS   - ???
   !     AGWO   - ???
   !     MST    - ???
   !     FRAC   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: amst, amstm, fao, fldp, flp, llmpf, lmst, lmstm

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     note that this subroutine only affects elements 4 & 5 of mst,
   !     elements 6-8 of frac

   !     ******************************************************
   !     warning,  the equations in this subroutine are based
   !     on those in the arm model.  some of the equations are
   !     not dimensionally homogeneous.  for example:
   !           amst( )= agws(inches) + agwo(inches/interval)
   !     thus, the results obtained for solute movement,
   !     particularly in the surface & upper layers, will
   !     probably be highly dependent on the simulation time
   !     interval (delt).  the arm model used delt of 5 mins
   !     and (occasionally) of 15 mins.
   !     ******************************************************

   !     find the lower layer moisture storage
   lmst = Lzs + (Igwi + Agwi)

   IF (lmst > 0.0) THEN
      !       there is lower layer moisture storage
      !       convert lower layer moisture storage to mass/area units
      lmstm = lmst * Cfinma

      !       calculate the percolating solutes retardation factor
      !       for lzs < (lzsn*llpf)
      llmpf = Lzs / (Lzsn * Llpf)
      IF (llmpf > 1.0) llmpf = 1.0

      !       determine the fraction of the lower layer solute
      !       in storage being percolated
      !       to active groundwater
      flp = llmpf * Agwi / lmst
      !       to inactive groundwater by deep percolation
      fldp = llmpf * Igwi / lmst
   ELSE
      !       there is no lower layer moisture storage so zero variables
      lmstm = 0.0
      flp = 0.0
      fldp = 0.0
   END IF

   !     find the active groundwater moisture storage
   amst = Agws + Agwo

   IF (amst > 0.0) THEN
      !       there is active groundwater moisture storage
      !       convert to mass units
      amstm = amst * Cfinma

      !       determine the fraction of the active groundwater solute
      !       in storage being removed by groundwater outflow
      fao = Agwo / amst
   ELSE
      !       there is no active groundwater moisture storage
      amstm = 0.0
      fao = 0.0
   END IF

   !     place computed values in groups
   Mst(4) = lmstm
   Mst(5) = amstm
   Frac(6) = flp
   Frac(7) = fldp
   Frac(8) = fao

END SUBROUTINE sublay


!     4.2(1).8.1

SUBROUTINE toplay(Surss, Suri, Cfinma, Suro, Infil, Ifwi, Uzi, Slmpf, Uzs, Ulpf, Perc, Uzsn, Ifws, &
      & Ifwo, Mst, Frac)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate the moisture and the fraction of solutes being
   !     transported in the topsoil (surface layer and upper
   !     layer)

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Surss
   REAL, INTENT(IN) :: Suri
   REAL, INTENT(IN) :: Cfinma
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Infil
   REAL, INTENT(IN) :: Ifwi
   REAL, INTENT(IN) :: Uzi
   REAL, INTENT(IN) :: Slmpf
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN) :: Ulpf
   REAL, INTENT(IN) :: Perc
   REAL, INTENT(IN) :: Uzsn
   REAL, INTENT(IN) :: Ifws
   REAL, INTENT(IN) :: Ifwo
   REAL, INTENT(OUT), DIMENSION(3) :: Mst
   REAL, INTENT(OUT), DIMENSION(5) :: Frac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SURSS  - ???
   !     SURI   - ???
   !     CFINMA - ???
   !     SURO   - surface output
   !     INFIL  - ???
   !     IFWI   - ???
   !     UZI    - ???
   !     SLMPF  - ???
   !     UZS    - initial upper zone storage
   !     ULPF   - ???
   !     PERC   - ???
   !     UZSN   - upper zone nominal storage
   !     IFWS   - ???
   !     IFWO   - ???
   !     MST    - ???
   !     FRAC   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fii, fio, fso, fsp, fup, imstm, ismst, sdown, smst, smstm, udown, ulmpf, umst, umstm

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     note that this subroutine only affects elements 1-3 of mst and
   !     elements 1-5 of frac

   !     ******************************************************
   !     warning,  the equations in this subroutine are based
   !     on those in the arm model.  some of the equations are
   !     not dimensionally homogeneous.  for example:
   !           smst( )= surss(inches) + suri(inches/interval)
   !     thus, the results obtained for solute movement,
   !     particularly in the surface & upper layers, will
   !     probably be highly dependent on the simulation time
   !     interval (delt).  the arm model used delt of 5 mins
   !     and (occasionally) of 15 mins.
   !     ******************************************************

   !     find the surface layer moisture storage
   smst = Surss + Suri

   IF (smst > 0.0) THEN
      !       there is surface layer moisture storage
      !       convert surface layer moisture storage to mass/area units
      smstm = smst * Cfinma

      !       determine the fraction of the surface layer solute in
      !       storage being removed in surface runoff
      fso = Suro / smst

      !       total downward water flux from the surface layer
      sdown = Infil + Ifwi + Uzi

      !       determine the fraction of the surface layer solute in
      !       storage being percolated
      !       the percolation multiplier factor (slmpf) is inputed not
      !       calculated
      fsp = Slmpf * sdown / smst
   ELSE
      !       there is no surface moisture storage, so zero variables
      smstm = 0.0
      fso = 0.0
      fsp = 0.0
   END IF

   !     find the upper layer principal moisture storage
   umst = Uzs + (Ifwi + Perc + Infil)

   IF (umst > 0.0) THEN
      !       there is upper layer principal moisture storage
      !       convert moisture storage to mass/area units
      umstm = umst * Cfinma

      !       determine the fraction of the upper layer solute in principal
      !       storage going to upper layer transitory (interflow) storage
      fii = Ifwi / umst

      !       total downward water flux from the upper layer
      udown = Infil + Perc

      !       calculate the percolating solutes retardation factor
      !       for uzs < (uzsn*ulpf)
      ulmpf = Uzs / (Uzsn * Ulpf)
      IF (ulmpf > 1.0) ulmpf = 1.0

      !       determine the fraction of the upper layer solute in storage
      !       being percolated
      fup = ulmpf * udown / umst
   ELSE
      !       there is no upper layer moisture storage, so zero variables
      umstm = 0.0
      fii = 0.0
      fup = 0.0
   END IF

   !     find upper layer transitory (interflow) moisture storage
   ismst = Ifws + Ifwo
   imstm = ismst * Cfinma

   IF (ismst > 0.0) THEN
      !       there is upper layer transitory (interflow) moisture storage
      !       determine the fraction of the upper layer transitory
      !       (interflow) solute in storage being removed by interflow
      !       outflow
      fio = Ifwo / ismst
   ELSE
      fio = 0.0
   END IF

   !     place computed values in groups
   Mst(1) = smstm
   Mst(2) = umstm
   Mst(3) = imstm
   Frac(1) = fso
   Frac(2) = fsp
   Frac(3) = fii
   Frac(4) = fup
   Frac(5) = fio

END SUBROUTINE toplay
