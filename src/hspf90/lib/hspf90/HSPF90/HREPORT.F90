SUBROUTINE preprt(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_crept, ONLY: &
         accum, &
         conid, &
         curtim, &
         datim, &
         decpla, &
         delt, &
         formfg, &
         maxacc, &
         maxcon, &
         messu, &
         msgfl, &
         mtim, &
         ncon, &
         nday, &
         nsrc, &
         pivlno, &
         reptfl, &
         reptno, &
         rptinf, &
         sdate, &
         sdig, &
         srched, &
         srcid, &
         srctrc, &
         sttrfg, &
         timhed, &
         timtrc, &
         title, &
         trncod, &
         trnkwd, &
         uunits
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for the report module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDELT  - simulation time interval in minutes ???
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     MAXOSV - maximum size of osv
   !     OSVKEY - key to where we are in OSV file

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION REPT1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, con, cont, i, i4, i7, initfg, nval, osvknd, osvkst, osvrec, ptr, sclu, sgrp, &
         & src, tbno, tbsb, tim
   INTEGER, DIMENSION(8 * MAXCON) :: ival
   CHARACTER(1), DIMENSION(24) :: kwdlb1
   CHARACTER(4), DIMENSION(6) :: kwdlib
   REAL :: stval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (kwdlib, kwdlb1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, repptr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   99004 FORMAT(" ", 132("-"))

   EXTERNAL exdate, hsckfl, itable, omsg, omstc, putosv, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (REsmfg/=1) THEN
      !       read in the rest of the osv from osvfl
      !       - not implemented in this release of hspf
      !       initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   sclu = 374
   i4 = 4
   i7 = 7

   MEssu = FIle(1)
   MSgfl = FIle(15)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99002) OPtno, Ndelt

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " ", 132("+"), /, " PROCESSING REPORT NO:", i4, "     TIME STEP(DELT):", i5, &
            &"  MINS")
   END IF

   !     place run interp info into common
   REptno = OPtno
   DElt = Ndelt
   CALL exdate(Sdatim, SDate)

   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO
   DO i = 1, 5
      DAtim(i) = Sdatim(i)
   END DO

   !     put english/metric units flag into common
   UUnits = Emfg

   !     size of osv for this operation
   osvrec = 35

   !     initialize counters
   PIvlno = 0

   !     get keyword and other strings
   sgrp = 11
   initfg = 1
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)

   READ(chstr, 99001) kwdlib
   READ(chstr, 99001) TRnkwd

   !     process table-type report-flags
   tbno = 1
   tbsb = 1
   nval = 9
   CALL itable(tbno, tbsb, nval, UUnits, RPtinf)

   !     check files - if not open, then open with standard name
   !       make sure output file is open
   IF (REptfl > 0) CALL hsckfl(REptfl)
   !       make sure input file is open
   IF (FOrmfg >= 4) CALL hsckfl(FOrmfg)

   IF (FOrmfg >= 1) THEN
      !       process table-type report-title
      tbno = 2
      tbsb = 1
      nval = 15
      CALL itable(tbno, tbsb, nval, UUnits, TItle)
   END IF

   !     process table-type report-src
   tbno = 3
   tbsb = 1
   nval = NSrc * 5
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   DO src = 1, NSrc
      SRcid(1, src) = ival(src * 5 - 4)
      SRcid(2, src) = ival(src * 5 - 3)
      SRcid(3, src) = ival(src * 5 - 2)
      SRcid(4, src) = ival(src * 5 - 1)
      SRcid(5, src) = ival(src * 5)
   END DO

   !     process table-type report-con
   tbno = 4
   tbsb = 1
   nval = NCon * 8
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   DO con = 1, NCon
      COnid(1, con) = ival(con * 8 - 7)
      COnid(2, con) = ival(con * 8 - 6)
      COnid(3, con) = ival(con * 8 - 5)
      COnid(4, con) = ival(con * 8 - 4)
      COnid(5, con) = ival(con * 8 - 3)
      SDig(con) = ival(con * 8 - 1)
      DEcpla(con) = ival(con * 8)

      !       check constituent transformation keyword
      WRITE(chstr(1:4), 99005) ival(con * 8 - 2)
      TRncod(con) = chkstr(i4, i7, chstr1, kwdlb1)

      IF (TRncod(con) == 0) THEN
         !         invalid keyword
         WRITE(chstr(1:4), 99005) ival(con * 8 - 2)
         CALL omstc(i4, chstr1)
         sgrp = 12
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      ELSE IF (TRncod(con) == 7) THEN
         !         field was left blank
         TRncod(con) = 1
      END IF

      !       determine the initial value to go into arrays/accumulators
      !       casentry trncod
      SELECT CASE (TRncod(con))
      CASE (1)
      CASE (2)
      CASE (3)
         !         case 3                 max
         stval = -1.0E30
         GOTO 50
      CASE (4)
         !         case 4                 min
         stval = +1.0E30
         GOTO 50
      CASE (5)
      END SELECT

      !         case 1, 2, and 5       sum, aver, and last
      stval = 0.0
      !         endcase

      50 MTim = int(MAXACC / (NSrc * NCon))
      DO src = 1, NSrc
         DO tim = 1, MTim
            ptr = repptr(NCon, NSrc, con, src, tim)
            ACcum(ptr) = stval
         END DO
      END DO

   END DO

   IF (FOrmfg >= 1) THEN
      !       process table-type report-summ
      tbno = 5
      tbsb = 1
      nval = 13
      CALL itable(tbno, tbsb, nval, UUnits, ival)
      DO i = 1, 5
         SRched(i) = ival(i)
         TImhed(i) = ival(i + 6)
      END DO
      STtrfg = ival(13)

      !       check source summary transformation keyword
      WRITE(chstr(1:4), 99005) ival(6)
      SRctrc = chkstr(i4, i7, chstr1, kwdlb1)

      IF (SRctrc == 0) THEN
         !         invalid keyword
         WRITE(chstr(1:4), 99005) ival(6)
         CALL omstc(i4, chstr1)
         sgrp = 12
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      ELSE IF (SRctrc == 7) THEN
         !         field was left blank
         SRctrc = 1
      END IF

      !       check time summary transformation keyword
      WRITE(chstr(1:4), 99005) ival(12)
      TImtrc = chkstr(i4, i7, chstr1, kwdlb1)

      IF (TImtrc == 0) THEN
         !         invalid keyword
         WRITE(chstr(1:4), 99005) ival(12)
         CALL omstc(i4, chstr1)
         sgrp = 12
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      ELSE IF (TImtrc == 7) THEN
         !         field was left blank
         TImtrc = 1
      END IF
   ELSE
      !       dummy values for database format
      SRctrc = 1
      TImtrc = 1
      STtrfg = 2
   END IF

   !     initialize timestep pointer
   CUrtim = 1

   !     write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      !       done processing message
      WRITE(MEssu, 99003) REptno
      99003 FORMAT(/, " FINISHED PROCESSING REPORT NO. ", i4, /, " ", 132("+"))
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(7(a4, 1X))
   99005 FORMAT(a4)

END SUBROUTINE preprt


SUBROUTINE report(Stivl, Width, Lstcal)
   USE hspf_scratch_crept, ONLY: &
         accum, &
         conid, &
         curtim, &
         cwid, &
         datim, &
         decpla, &
         delt, &
         edayfg, &
         emonfg, &
         epyrfg, &
         formfg, &
         ifp, &
         ivl, &
         ivl1, &
         maxacc, &
         maxcon, &
         maxsrc, &
         maxtim, &
         messu, &
         msgfl, &
         mtim, &
         ncon, &
         nday, &
         ndays, &
         nsrc, &
         pcode, &
         pivlno, &
         plin, &
         pwid, &
         pyrend, &
         reptfl, &
         reptno, &
         sdig, &
         srched, &
         srcid, &
         srctrc, &
         sttrfg, &
         timhed, &
         timlab, &
         timtrc, &
         title, &
         trncod, &
         trnkwd
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write a report to disk.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Lstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - of inpad
   !     WIDTH  - inpad width
   !     LSTCAL - flag indicating last interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION REPT2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1, mpivl
   REAL, DIMENSION(6), SAVE :: stval

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: con, dum1, dum2, dum3, idelt, ptr, ptr1, ptr2, ptr3, sclu, src, tim
   REAL, ALLOCATABLE, DIMENSION(:) :: sumsrc
   REAL, DIMENSION(MAXCON * MAXSRC) :: sumtim
   REAL, DIMENSION(MAXCON) :: sumts
   REAL :: val

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: repptr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1/1/, mpivl/999999/
   DATA stval/0.0, 0.0, -1.0E30, 1.0E30, 0.0, 0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, repwrt, rptlab, trans

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ALLOCATE(sumsrc(MAXCON * MAXTIM))

   sclu = 374

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl1 + 1

      !       increment date/time
      CALL addtim(idelt, NDay, mpivl, PYrend, DAtim, PIvlno, NDays, dum1, dum2, dum3, EDayfg, &
            & EMonfg, EPyrfg)

      IF (CUrtim <= MTim) THEN
         !         ready to handle new data

         !         accumulation loop
         DO con = 1, NCon
            DO src = 1, NSrc
               IF (IFp(con, src) >= 1) THEN
                  !               fetch and accumulate value
                  val = PAd(IFp(con, src) + IVl1)
                  !               accumulate according to trasformation code
                  !               for now, treat AVER as SUM by using I1 instead of NIVL
                  ptr = repptr(NCon, NSrc, con, src, CUrtim)
                  CALL trans(TRncod(con), i1, val, ACcum(ptr))
               END IF
            END DO
         END DO

         IF (((PCode == 3) .AND. (EDayfg == 1)) .OR. ((PCode == 4) .AND. (EMonfg == 1)) .OR. &
               & ((PCode == 5) .AND. (EPyrfg == 1))) THEN
            !           we have reached the end of the current accumulation period
            IF (PIvlno > 1) THEN
               !             do averaging as needed
               DO con = 1, NCon
                  IF (TRncod(con) == 2) THEN
                     !                 this sum must be divided by number of intervals
                     DO src = 1, NSrc
                        ptr = repptr(NCon, NSrc, con, src, CUrtim)
                        ACcum(ptr) = ACcum(ptr) / PIvlno
                     END DO
                  END IF
               END DO
            END IF

            !           create time label for current timestep
            CALL rptlab(DAtim, PCode, TImlab(1, CUrtim))

            !           increment interval pointer and reset interval counter
            CUrtim = CUrtim + 1
            PIvlno = 0
         END IF
      END IF

      !       end of interval loop
   END DO

   IF (Lstcal == 1) THEN
      !       time to write out report

      !         undo last interval pointer increment - accumulator empty
      IF ((PIvlno == 0) .OR. (CUrtim > MTim)) CUrtim = CUrtim - 1

      IF (CUrtim >= 1) THEN
         !         at least one value was accumulated

         !         compute summaries
         DO con = 1, NCon

            !           initialize overall summary
            IF (STtrfg == 1) THEN
               !             overall summary is based on time summaries
               sumts(con) = stval(SRctrc)
            ELSE IF (STtrfg == 2) THEN
               !             overall summary is based on source summaries
               sumts(con) = stval(TImtrc)
            END IF

            !           summaries over sources
            DO tim = 1, CUrtim
               ptr2 = repptr(NCon, i1, con, tim, i1)
               sumsrc(ptr2) = stval(SRctrc)
               DO src = 1, NSrc
                  ptr1 = repptr(NCon, NSrc, con, src, tim)
                  CALL trans(SRctrc, NSrc, ACcum(ptr1), sumsrc(ptr2))
               END DO
               !               overall summary is based on source summaries
               IF (STtrfg == 2) CALL trans(TImtrc, CUrtim, sumsrc(ptr2), sumts(con))
            END DO

            !           summaries over time
            DO src = 1, NSrc
               ptr2 = repptr(NCon, i1, con, src, i1)
               sumtim(ptr2) = stval(TImtrc)
               DO tim = 1, CUrtim
                  ptr1 = repptr(NCon, NSrc, con, src, tim)
                  CALL trans(TImtrc, CUrtim, ACcum(ptr1), sumtim(ptr2))
               END DO
               !               overall summary is based on source summaries
               IF (STtrfg == 1) CALL trans(SRctrc, CUrtim, sumtim(ptr2), sumts(con))
            END DO

         END DO

         IF (SRctrc == 6) THEN
            !           percent source summary - divide through by total for all sources
            DO src = 1, NSrc
               DO con = 1, NCon
                  DO tim = 1, CUrtim
                     ptr1 = repptr(NCon, NSrc, con, src, tim)
                     ptr2 = repptr(NCon, i1, con, tim, i1)
                     IF (sumsrc(ptr2) == 0.0) THEN
                        !                   avoid division by zero
                        ACcum(ptr1) = 0.0
                     ELSE
                        !                   calculate percentage
                        ACcum(ptr1) = ACcum(ptr1) / sumsrc(ptr2) * 100.0
                     END IF
                  END DO
                  ptr3 = repptr(NCon, i1, con, src, i1)
                  IF (sumts(con) == 0.0) THEN
                     !                 avoid division by zero
                     sumtim(ptr3) = 0.0
                  ELSE
                     !                 calculate percentage
                     sumtim(ptr3) = sumtim(ptr3) / sumts(con) * 100.0
                  END IF
               END DO
            END DO
            DO con = 1, NCon
               DO tim = 1, CUrtim
                  ptr2 = repptr(NCon, i1, con, tim, i1)
                  sumsrc(ptr2) = 100.0
               END DO
               sumts(con) = 100.0
            END DO
         END IF

         CALL repwrt(REptno, REptfl, FOrmfg, TItle, NSrc, SRcid, NCon, COnid, CUrtim, TImlab, &
               & MAXCON, MAXACC, ACcum, sumtim, sumsrc, sumts, SDig, DEcpla, TRncod, TRnkwd, &
               & SRched, TImhed, CWid, PWid, PLin, sclu, MEssu, MSgfl, IFp)
      END IF
   END IF

END SUBROUTINE report


SUBROUTINE rptlab(Datim, Pcode, Timlab)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Create the current time label based on date and print
   !     interval code.

   !  + + + DUMMY ARGUMENTS + + +
   !     + + + LOCAL VARIABLES

   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Pcode
   INTEGER, INTENT(OUT), DIMENSION(3) :: Timlab

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(3), DIMENSION(12), SAVE :: monnam

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: buff
   INTEGER, DIMENSION(5) :: curdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA monnam/"Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"/

   !  + + + EXTERNALS + + +
   EXTERNAL exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL exdate(Datim, curdat)

   IF (Pcode == 5) THEN
      !       annual label
      WRITE(buff, 99002) curdat(1)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(i4, 8X)
   ELSE IF (Pcode == 4) THEN
      !       monthly label
      WRITE(buff, 99003) monnam(curdat(2)), curdat(1)
      99003 FORMAT(a3, 1X, i4, 4X)
   ELSE IF (Pcode == 3) THEN
      !       daily label
      WRITE(buff, 99004) curdat(3), monnam(curdat(2)), curdat(1)
      99004 FORMAT(i2, 1X, a3, 1X, i4, 1X)
   END IF
   READ(buff, 99001) Timlab

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(3A4)

END SUBROUTINE rptlab


SUBROUTINE repwrt(Reptno, Reptfl, Formfg, Title, Nsrc, Srcid, Ncon, Conid, Curtim, Timlab, Maxcon,&
      & Maxacc, Accum, Sumtim, Sumsrc, Sumts, Sdig, Decpla, Trncod, Trnkwd, Srched, &
      & Timhed, Cwid, Pwid, Plin, Sclu, Messu, Msgfl, Ifp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXFLD = 50, MAXLIN = 40

   !  + + + PURPOSE + + +
   !     Write out a report in user-defined format.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Reptno
   INTEGER, INTENT(IN) :: Reptfl
   INTEGER, INTENT(IN) :: Formfg
   INTEGER, INTENT(IN), DIMENSION(15) :: Title
   INTEGER, INTENT(IN) :: Nsrc
   INTEGER, INTENT(IN), DIMENSION(5, Nsrc) :: Srcid
   INTEGER, INTENT(IN) :: Ncon
   INTEGER, INTENT(IN), DIMENSION(5, Ncon) :: Conid
   INTEGER, INTENT(IN) :: Curtim
   INTEGER, INTENT(IN), DIMENSION(3, Curtim) :: Timlab
   INTEGER, INTENT(IN) :: Maxcon
   INTEGER, INTENT(IN) :: Maxacc
   REAL, INTENT(IN), DIMENSION(Maxacc) :: Accum
   REAL, INTENT(IN), DIMENSION(Ncon * Nsrc) :: Sumtim
   REAL, INTENT(IN), DIMENSION(Ncon * Curtim) :: Sumsrc
   REAL, INTENT(IN), DIMENSION(Ncon) :: Sumts
   INTEGER, INTENT(IN), DIMENSION(Ncon) :: Sdig
   INTEGER, INTENT(IN), DIMENSION(Ncon) :: Decpla
   INTEGER, INTENT(IN), DIMENSION(Ncon) :: Trncod
   INTEGER, INTENT(IN), DIMENSION(7) :: Trnkwd
   INTEGER, INTENT(IN), DIMENSION(5) :: Srched
   INTEGER, INTENT(IN), DIMENSION(5) :: Timhed
   INTEGER, INTENT(IN) :: Cwid
   INTEGER, INTENT(IN) :: Pwid
   INTEGER, INTENT(IN) :: Plin
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(Maxcon, Nsrc) :: Ifp

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: at, blank, comma
   CHARACTER(4), DIMENSION(9), SAVE :: atkwd
   INTEGER, SAVE :: i0, i1, i1000, i12, i20, i256, i3, i4, i60, i9
   CHARACTER(3), DIMENSION(3), SAVE :: inkwd, lvkwd

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: a, atpos, b, bpos, buflen, con, cont, errflg, fld, fmtlen, fpos, i, initfg, j, key, &
         & kpos, ldec, linect, linept, loopfg, nfld, nxtat, nxtfmt, ptr, rem, sgrp, src, tim, &
         & valfg, wrtflg
   CHARACTER(1), DIMENSION(36) :: atkwd1
   CHARACTER(256), DIMENSION(MAXLIN) :: buff
   CHARACTER(1) :: ctab, delim
   INTEGER, DIMENSION(MAXFLD) :: fldcol, fldkey, fldlen, fldpos
   INTEGER, DIMENSION(3, MAXFLD) :: fldsub
   CHARACTER(256) :: fmt
   CHARACTER(1), DIMENSION(256) :: fmt1
   CHARACTER(1), DIMENSION(9) :: inkwd1, lvkwd1
   INTEGER, DIMENSION(3) :: levct, lpidx, lplev, maxlp, rpecnt, sub
   CHARACTER(1000) :: obuff
   CHARACTER(1), DIMENSION(1000) :: obuff1
   CHARACTER(60) :: tbuff
   CHARACTER(1), DIMENSION(60) :: tbuff1
   REAL :: val

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(fmt, fmt1), (obuff, obuff1), (tbuff, tbuff1), (atkwd, atkwd1), &
         & (lvkwd, lvkwd1), (inkwd, inkwd1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, lenstr, repptr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i3, i4, i9, i12, i20, i60, i256, i1000/0, 1, 3, 4, 9, 12, 20, 60, 256, 1000/
   DATA at, blank, comma/"@", " ", ","/
   DATA atkwd/"LOOP", "TITL", "TRAN", "CON:", "SRC:", "TIM:", "SSUM", "TSUM", "BLAN"/
   DATA lvkwd, inkwd/"TAB", "ROW", "COL", "CON", "SRC", "TIM"/
   99003 FORMAT(i2, 1X, i2, 1X, i2)

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, decchx, lftstr, rhtstr, rpindx, wmsgtt, zipc, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set error counters
   rpecnt(1) = 0
   rpecnt(2) = 0
   rpecnt(3) = 0

   ctab = char(9)
   IF (Cwid == -1) THEN
      !       tab-delimited buffer
      delim = ctab
   ELSE IF (Cwid == -2) THEN
      !       comma-delimited buffer
      delim = comma
   END IF

   IF (Formfg == 0) THEN
      !       database format
      DO con = 1, Ncon
         DO src = 1, Nsrc
            IF (Ifp(con, src) >= 1) THEN
               !             a timeseries was input for this variable
               DO tim = 1, Curtim
                  ptr = repptr(Ncon, Nsrc, con, src, tim)
                  val = Accum(ptr)
                  CALL zipc(i1000, blank, obuff1)
                  bpos = 1
                  IF (Cwid >= 1) THEN
                     !                 formatted buffer
                     CALL decchx(val, Cwid, Sdig(con), Decpla(con), obuff1(1))
                     CALL rhtstr(Cwid, obuff1(1))
                     WRITE(Reptfl, 99007)(Conid(j, con), j = 1, 5), (Srcid(j, src), j = 1, 5), &
                           & (Timlab(j, tim), j = 1, 3), (obuff1(j), j = 1, Cwid)
                     99007 FORMAT(2(5A4), 3A4, 100A1)
                  ELSE
                     !                 delimited buffer
                     WRITE(obuff(1:20), 99004)(Conid(j, con), j = 1, 5)
                     CALL lftstr(i20, obuff1(1))
                     bpos = lenstr(i1000, obuff1) + 1
                     obuff1(bpos) = delim
                     WRITE(obuff(bpos + 1:bpos + 20), 99004)(Srcid(j, src), j = 1, 5)
                     CALL lftstr(i20, obuff1(bpos + 1))
                     bpos = lenstr(i1000, obuff1) + 1
                     obuff1(bpos) = delim
                     WRITE(obuff(bpos + 1:bpos + 12), 99004)(Timlab(j, tim), j = 1, 3)
                     CALL lftstr(i12, obuff1(bpos + 1))
                     bpos = lenstr(i1000, obuff1) + 1
                     obuff1(bpos) = delim
                     CALL decchx(val, i20, Sdig(con), Decpla(con), obuff1(bpos + 1))
                     CALL lftstr(i20, obuff1(bpos + 1))
                     buflen = lenstr(i1000, obuff1)
                     WRITE(Reptfl, 99006)(obuff1(j), j = 1, buflen)
                  END IF
               END DO
            END IF
         END DO
      END DO
   ELSE
      !       tabular format
      loopfg = 0
      linect = 0
      i = 3
      CALL zipi(i, i0, lplev)
      CALL zipi(i, i0, lpidx)

      IF (Formfg >= 4) THEN
         !         first rewind format file in case it is used by more than 1 report
         REWIND(Formfg)
      ELSE
         !         initialize for reading template
         initfg = 1
      END IF

      !       begin loop on tables
      levct(1) = 0
      maxlp(1) = 1
      50 levct(1) = levct(1) + 1
      linept = 0

      !         begin loop on format lines

      !           first, fetch a new line from input file, wdm file, or stored buffer
      100 IF (levct(1) >= 2) THEN
         !             fetch line from buffer
         linept = linept + 1
         fmt = buff(linept)
         fmtlen = lenstr(i256, fmt1)
         IF (linept < linect) THEN
            !               more lines to read after this one
            cont = 1
         ELSE
            !               last line
            cont = 0
         END IF
      ELSE
         !             reading lines for first time
         IF (Formfg >= 4) THEN
            !               using format file
            READ(Formfg, 99001, END=200) fmt

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(a256)
            fmtlen = lenstr(i256, fmt1)
            cont = 1
         ELSE
            !               template in message file
            sgrp = Formfg
            fmtlen = 80
            CALL wmsgtt(Msgfl, Sclu, sgrp, initfg, fmtlen, fmt1, cont)
            initfg = 0
         END IF
         i = 256 - fmtlen
         CALL zipc(i, blank, fmt1(fmtlen + 1))
         IF ((loopfg == 1) .AND. (levct(1) == 1)) THEN
            !               first time through loop - store unexpanded line
            linect = linect + 1
            buff(linect) = fmt
         END IF
      END IF

      !           begin loop on rows
      levct(2) = 0
      maxlp(2) = 1
      wrtflg = 1
      nfld = 0
      150 levct(2) = levct(2) + 1
      fpos = 1

      IF (levct(2) == 1) THEN
         !               first time through for this row

         IF (Cwid >= 1) THEN
            !                 copy format into output buffer
            obuff = fmt
            buflen = fmtlen
         ELSE
            !                 blank output buffer for delimited file
            CALL zipc(i1000, blank, obuff1)
            buflen = 1
         END IF
         bpos = 1
         Loop_1_1: DO

            !               begin loop on fields
            maxlp(3) = 1
            errflg = 0
            rem = fmtlen - fpos + 1
            IF (rem >= 1) THEN
               !                   search rest of line for next field
               atpos = strfnd(rem, fmt1(fpos), i1, at)
            ELSE
               !                   at end of line
               atpos = 0
            END IF
            IF (atpos >= 1) THEN
               !                   process a field marker

               !                   move pointers in format and output buffer
               fpos = fpos + atpos - 1
               bpos = bpos + atpos - 1

               !                   look for next field
               rem = fmtlen - fpos
               IF (rem >= 1) THEN
                  !                     look for next field, if any
                  nxtat = strfnd(rem, fmt1(fpos + 1), i1, at)
               ELSE
                  nxtat = 0
               END IF

               !                   process keyword
               key = chkstr(i4, i9, fmt1(fpos + 1), atkwd1)
               IF (key/=1) THEN
                  !                     this is a normal line
                  nfld = nfld + 1
                  fldkey(nfld) = key
                  fldpos(nfld) = bpos
                  fldsub(1, nfld) = 0
                  fldsub(2, nfld) = 0
                  fldsub(3, nfld) = 0
                  IF (key == 2) THEN
                     !                       insert title
                     fldlen(nfld) = 60
                  ELSE IF (key == 3) THEN
                     !                       insert transform code for a constituent
                     fldlen(nfld) = 4
                     CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 6:fpos + 7), levct, &
                           lpidx(1), i1, Ncon, rpecnt, maxlp, errflg, fldsub(1, nfld))
                  ELSE IF (key == 4) THEN
                     !                       insert name of a constituent
                     fldlen(nfld) = 20
                     CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 5:fpos + 6), levct, &
                           lpidx(1), i1, Ncon, rpecnt, maxlp, errflg, fldsub(1, nfld))
                  ELSE IF (key == 5) THEN
                     !                       insert name of a source
                     fldlen(nfld) = 20
                     CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 5:fpos + 6), levct, &
                           lpidx(2), i1, Nsrc, rpecnt, maxlp, errflg, fldsub(2, nfld))
                  ELSE IF (key == 6) THEN
                     !                       insert timestep label
                     fldlen(nfld) = 12
                     CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 5:fpos + 6), levct, &
                           lpidx(3), i1, Curtim, rpecnt, maxlp, errflg, fldsub(3, nfld))
                  ELSE IF ((key == 7) .OR. (key == 8)) THEN
                     !                       insert source or time summary header
                     READ(fmt(fpos + 6:fpos + 7), 99002, ERR=152) fldlen(nfld)
                     99002 FORMAT(i2)
                     !                           error in summary header width
                     IF ((fldlen(nfld) <= 1) .OR. (fldlen(nfld) >= 20)) GOTO 152
                     GOTO 154
                     !                         error - bad summary header width
                     152 WRITE(*, *) "ERROR - BAD SUMMARY HEADER WIDTH"
                     STOP 1
                  ELSE IF (key == 9) THEN
                     !                       blank field
                     IF (Cwid >= 1) THEN
                        !                         formatted buffer - skip at least keyword width
                        fldlen(nfld) = max(Cwid, 6)
                     ELSE
                        !                         delimited buffer
                        fldlen(nfld) = 1
                     END IF
                  ELSE
                     !                       value field
                     IF (Cwid >= 1) THEN
                        !                         formatted buffer - use natural column width
                        fldlen(nfld) = Cwid
                     ELSE
                        !                         delimited buffer - skip to next character
                        fldlen(nfld) = 1
                     END IF

                     !                       get first index - constituent
                     CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 1:fpos + 2), levct, &
                           lpidx(1), i1, Ncon, rpecnt, maxlp, errflg, fldsub(1, nfld))
                     !                         get second index - source
                     IF (errflg == 0) CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 4:fpos + &
                           5), levct, lpidx(2), i0, Nsrc, rpecnt, maxlp, errflg, fldsub(2, nfld))
                     !                         get third index - timestep
                     IF (errflg == 0) CALL rpindx(Reptno, Messu, Msgfl, Sclu, fmt(fpos + 7:fpos + &
                           8), levct, lpidx(3), i0, Curtim, rpecnt, maxlp, errflg, fldsub(3, nfld))
                  END IF
                  154 IF (errflg == 0) THEN
                     !                       process column information for this field
                     fldcol(nfld) = maxlp(3)

                     IF (Cwid >= 1) THEN
                        !                         formatted buffer
                        IF (maxlp(3) > 1) THEN
                           !                           this field loops on columns

                           !                           correct field length for column width
                           fldlen(nfld) = Cwid

                           !                           update buffer and pointer

                           !                           compute expanded width
                           i = Cwid * fldcol(nfld)

                           !                           make sure there is room in the buffer
                           j = i1000 - bpos + 1
                           i = min(i, j)

                           !                           make sure field doesn't step on next keyword
                           !                           in case cwid is bigger than keyword spacing
                           !                           - subsequent fields will be pushed back
                           nxtfmt = fldlen(nfld)
                           !                             don't overwrite next field marker
                           IF (nxtat >= 1) nxtfmt = min(nxtat, nxtfmt)

                           !                           push rest of buffer back to make room for
                           ! columns
                           b = bpos + nxtfmt
                           a = buflen - b + 1
                           CALL copyc(a, obuff1(b), obuff1(bpos + i))

                           !                           blank out added space for columns 2-n
                           a = i - Cwid
                           CALL zipc(a, blank, obuff1(bpos + Cwid))

                           !                           update buffer pointer and length
                           bpos = bpos + i
                           buflen = lenstr(i1000, obuff)

                           !                           update position in format
                           fpos = fpos + nxtfmt
                        ELSE
                           !                           not a looped column
                           !                             truncate this field to avoid stepping on
                           ! next
                           IF (nxtat >= 1) fldlen(nfld) = min(nxtat, fldlen(nfld))

                           !                           update buffer pointer
                           bpos = bpos + fldlen(nfld)

                           !                           update position in format
                           fpos = fpos + fldlen(nfld)
                        END IF

                        !                           extend output buffer to end of last field
                        IF (bpos > buflen) buflen = bpos
                        !                         delimited buffer
                     ELSE IF (maxlp(3) > 1) THEN
                        !                           this field loops on columns

                        !                           move forward one char in format to get next
                        ! field
                        fpos = fpos + 1
                     ELSE
                        !                           no column loop - update position in format
                        fpos = fpos + fldlen(nfld)
                     END IF
                  ELSE
                     !                        there was an error reading a subscript
                     fldkey(nfld) = -1
                  END IF
                  !                     loop keyword
               ELSE IF (loopfg == 0) THEN
                  !                       havent processed loop line yet
                  loopfg = 1
                  wrtflg = 0

                  !                       parse loop keywords
                  rem = rem - 6
                  fpos = fpos + 6
                  DO i = 1, 3
                     kpos = strfnd(rem, fmt1(fpos), i3, lvkwd1(i * 3 - 2))
                     IF (kpos >= 1) THEN
                        !                           loop keyword found
                        kpos = kpos + fpos - 1
                        lplev(i) = chkstr(i3, i3, fmt1(kpos + 4), inkwd1)
                        IF (lplev(i) == 0) STOP "INVALID LOOP INDEX NAME"
                        DO j = 1, i - 1
                           IF (lplev(i) == lplev(j)) STOP "DUPLICATE LOOP NOT ALLOWED"
                        END DO
                        lpidx(lplev(i)) = i
                     END IF
                  END DO
               END IF
            END IF

            !               end of loop on fields
            IF ((atpos < 1) .OR. (fpos >= fmtlen)) EXIT Loop_1_1
         END DO Loop_1_1
      END IF

      !             fill in values of fields for current row
      bpos = 1
      DO fld = 1, nfld
         bpos = fldpos(fld)

         !               begin loop on columns
         levct(3) = 0
         Loop_2_2: DO
            levct(3) = levct(3) + 1

            !                 set temporary subscripts
            DO i = 1, 3
               sub(i) = fldsub(i, fld)
               !                     reset temporary subscript for current loop
               IF ((lpidx(i) >= 1) .AND. (sub(i) >= 1)) sub(i) = levct(lpidx(i))
            END DO

            con = sub(1)
            src = sub(2)
            tim = sub(3)
            CALL zipc(i60, blank, tbuff1)
            IF (fldkey(fld)/=0) THEN
               !                   character variable
               IF (fldkey(fld) == 2) THEN
                  !                     insert title
                  WRITE(tbuff, 99004)(Title(i), i = 1, 15)
               ELSE IF (fldkey(fld) == 3) THEN
                  !                     insert transform code for a constituent
                  WRITE(tbuff, 99004) Trnkwd(Trncod(con))
               ELSE IF (fldkey(fld) == 4) THEN
                  !                     insert name of a constituent
                  WRITE(tbuff, 99004)(Conid(i, con), i = 1, 5)
               ELSE IF (fldkey(fld) == 5) THEN
                  !                     insert name of a source
                  WRITE(tbuff, 99004)(Srcid(i, src), i = 1, 5)
               ELSE IF (fldkey(fld) == 6) THEN
                  !                     insert timestep label
                  WRITE(tbuff, 99004)(Timlab(i, tim), i = 1, 3)
               ELSE IF (fldkey(fld) == 7) THEN
                  !                     insert source summary header
                  WRITE(tbuff, 99004)(Srched(i), i = 1, 5)
               ELSE IF (fldkey(fld) == 8) THEN
                  !                     insert time summary header
                  WRITE(tbuff, 99004)(Timhed(i), i = 1, 5)
               END IF
               IF (Cwid <= -1) THEN
                  !                     delimited buffer
                  bpos = lenstr(i1000, obuff1) + 1
                  CALL lftstr(i60, tbuff1)
                  a = lenstr(i60, tbuff1)
                  !                       something to write
                  IF (a >= 1) CALL copyc(a, tbuff1, obuff1(bpos))
                  buflen = max(bpos + a, i1)
                  obuff1(buflen) = delim
               ELSE
                  !                     formatted buffer
                  CALL copyc(fldlen(fld), tbuff1, obuff1(bpos))
                  IF (fldcol(fld) >= 2) THEN
                     !                       right-justify column header
                     j = min(fldlen(nfld), Cwid)
                     CALL rhtstr(fldlen(fld), obuff1(bpos))
                  END IF
               END IF
            ELSE
               !                   value field

               valfg = 1
               val = -999.0
               IF (tim == 0) THEN
                  !                     time step summary requested
                  IF (src == 0) THEN
                     !                       summary for sum of sources
                     val = Sumts(con)
                     !                       summary for single source
                  ELSE IF (Ifp(con, src) >= 1) THEN
                     !                         a timeseries was input for this variable
                     ptr = repptr(Ncon, i1, con, src, i1)
                     val = Sumtim(ptr)
                  ELSE
                     !                         skip - no timeseries
                     valfg = 0
                  END IF
                  !                     single time step
               ELSE IF (src == 0) THEN
                  !                       sum of sources
                  ptr = repptr(Ncon, i1, con, tim, i1)
                  val = Sumsrc(ptr)
                  !                       single source
               ELSE IF (Ifp(con, src) >= 1) THEN
                  !                         a timeseries was input for this variable
                  ptr = repptr(Ncon, Nsrc, con, src, tim)
                  val = Accum(ptr)
               ELSE
                  !                         skip - no timeseries
                  valfg = 0
               END IF
               IF (Cwid < 1) THEN
                  !                     delimited buffer
                  bpos = lenstr(i1000, obuff1)
                  IF (valfg == 1) THEN
                     !                       write value
                     WRITE(obuff(bpos + 1:bpos + 20), 99005) val
                     99005 FORMAT(1PE20.5)
                     CALL lftstr(i20, obuff1(bpos + 1))
                     a = lenstr(i20, obuff1(bpos + 1)) + 1
                  ELSE
                     !                       null value - only write delimiter
                     a = 1
                  END IF
                  buflen = bpos + a
                  obuff1(buflen) = delim
                  !                     formatted buffer
               ELSE IF (valfg == 1) THEN
                  !                       write value
                  IF (abs(val) >= 1.0E+08) THEN
                     !                         force exponential format
                     ldec = -Decpla(con)
                  ELSE
                     !                         allow general format
                     ldec = Decpla(con)
                  END IF
                  CALL decchx(val, Cwid, Sdig(con), ldec, obuff1(bpos))
                  CALL rhtstr(Cwid, obuff1(bpos))
               ELSE
                  !                       null value - blank out
                  CALL zipc(Cwid, blank, obuff1(bpos))
               END IF
            END IF
            bpos = bpos + fldlen(fld)
            IF ((loopfg < 1) .OR. (levct(3) >= fldcol(fld))) EXIT Loop_2_2
         END DO Loop_2_2
      END DO
      IF (wrtflg == 1) THEN
         !               write current row to report
         !                 skip final delimiter
         IF ((buflen >= 2) .AND. (Cwid <= -1)) buflen = buflen - 1
         WRITE(Reptfl, 99006)(obuff1(i), i = 1, buflen)
      END IF

      !           end of loop on rows
      IF ((loopfg >= 1) .AND. (levct(2) < maxlp(2))) GOTO 150

      !         end of loop on format lines
      IF (cont == 1) GOTO 100

      !         here on end of file

      !         end of loop on tables
      200 IF ((loopfg >= 1) .AND. (levct(1) < maxlp(1))) GOTO 50

   END IF

   CLOSE(Reptfl)

   !     + + + OUTPUT FORMATS + + +
   99004 FORMAT(15A4)
   99006 FORMAT(1000A1)

END SUBROUTINE repwrt


SUBROUTINE rpindx(Reptno, Messu, Msgfl, Sclu, Buff, Levct, Loopfg, Min, Max, Rpecnt, Maxlp, &
      & Errflg, Index)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Returns index based on text, loop status, and allowable range

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Reptno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   CHARACTER(2), INTENT(IN) :: Buff
   INTEGER, INTENT(IN), DIMENSION(3) :: Levct
   INTEGER, INTENT(IN) :: Loopfg
   INTEGER, INTENT(IN) :: Min
   INTEGER, INTENT(IN) :: Max
   INTEGER, INTENT(INOUT), DIMENSION(3) :: Rpecnt
   INTEGER, INTENT(OUT), DIMENSION(3) :: Maxlp
   INTEGER, INTENT(INOUT) :: Errflg
   INTEGER, INTENT(INOUT) :: Index

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(2), SAVE :: stars

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA stars/"**"/

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Errflg = 0

   READ(Buff, 99001, ERR=100) Index

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i2)
   GOTO 200
   !       not a valid number
   100 IF (Buff/=stars) THEN
      !         error - invalid numeric input
      sgrp = 21
      CALL omsti(Reptno)
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Rpecnt(1))
      !      write (*,*) 'invalid numeric input'
      Errflg = 1
      Index = 1
      !         check if implied loop is legal
   ELSE IF (Loopfg >= 1) THEN
      !           there is a legal loop for this index
      Index = Levct(Loopfg)
      Maxlp(Loopfg) = Max
   ELSE
      !           error - no legal loop declared
      sgrp = 21
      CALL omsti(Reptno)
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Rpecnt(1))
      !      write (*,*) 'error - no legal loop declared'
      Errflg = 1
      Index = 1
   END IF

   200 IF (Errflg == 0) THEN
      !       check index against range
      IF ((Index < Min) .OR. (Index > Max)) THEN
         !         error - index out of bounds
         sgrp = 22
         CALL omsti(Reptno)
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Rpecnt(2))
         !      write (*,*) 'index out of bounds'
         Errflg = 1
         Index = 1
      END IF
   END IF

END SUBROUTINE rpindx


FUNCTION repptr(Ncon, Nsrc, Con, Src, Tim)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute 1-dimensional pointer from 3 virtual subscripts

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncon
   INTEGER, INTENT(IN) :: Nsrc
   INTEGER, INTENT(IN) :: Con
   INTEGER, INTENT(IN) :: Src
   INTEGER, INTENT(IN) :: Tim

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER :: repptr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   repptr = (Tim - 1) * Ncon * Nsrc + (Src - 1) * Ncon + Con

END FUNCTION repptr
