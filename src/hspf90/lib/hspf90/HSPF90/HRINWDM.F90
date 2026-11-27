SUBROUTINE prowds(Msgfl, Messu, Wdmsfl, Volno, Memn, Memsb, Syst, Gapst, Amdst, Sdatim, Edatim, &
      & Trflag, Syskw1, Amdkw1, Gapkw1, Ihmfg, Ecount, Delt, Unt, Kind, Gapcd, Amdcd, &
      & Qlfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     check attributes for a reference to a time series dataset
   !     in a wdm file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Volno
   CHARACTER(6), INTENT(IN) :: Memn
   INTEGER, INTENT(IN), DIMENSION(2) :: Memsb
   CHARACTER(4), INTENT(IN) :: Syst
   CHARACTER(4), INTENT(IN) :: Gapst
   CHARACTER(4), INTENT(IN) :: Amdst
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Trflag
   CHARACTER(1), INTENT(IN), DIMENSION(8) :: Syskw1
   CHARACTER(1), INTENT(IN), DIMENSION(12) :: Amdkw1
   CHARACTER(1), INTENT(IN), DIMENSION(8) :: Gapkw1
   INTEGER, INTENT(IN) :: Ihmfg
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Delt
   INTEGER, INTENT(OUT) :: Unt
   INTEGER, INTENT(OUT) :: Kind
   INTEGER, INTENT(INOUT) :: Gapcd
   INTEGER, INTENT(OUT) :: Amdcd
   INTEGER, INTENT(OUT) :: Qlfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - fortran unit number of HSPF message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     WDMSFL - watershed data management file unit number
   !     VOLNO  - wdm dataset number
   !     MEMN   - member name
   !     MEMSB  -
   !     SYST   - ???
   !     GAPST  - ???
   !     AMDST  - ???
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     TRFLAG - input(0) or output(1) flag
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     SYSKW1 - ???
   !     AMDKW1 - access mode keyword library
   !     GAPKW1 - ???
   !     ECOUNT - count(s) of specific errors
   !     DELT   - dataset time interval in minutes
   !     UNT    - ???
   !     KIND   - ???
   !     GAPCD  - ???
   !     AMDCD  - ???
   !     QLFG   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(7), SAVE :: conv
   INTEGER, DIMENSION(5), SAVE :: timfct

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aggrcd, endfg, errcod, gpflg, i, i1, i2, i3, i4, ok, retcd1, retcd2, retcod, rwflag, &
         & saind, sclu, sgrp, strtfg, tcode, tdsfrc, tsform, tsstep, untds, untusr, vbtime
   CHARACTER(4) :: chstr, tstyp
   CHARACTER(1), DIMENSION(4) :: chstr1, tstyp1
   INTEGER, DIMENSION(6) :: dsend, dsstrt, rnend, rnstrt
   INTEGER, DIMENSION(1) :: itmp
   REAL, DIMENSION(1) :: rtmp
   REAL :: tsfill

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tstyp, tstyp1)

   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA conv/60, 60, 24, 999, 12, 100, 999/
   DATA timfct/0, 1, 60, 1440, 43200/

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, omsg, omstc, omsti, timadd, timhtw, wdbsgc, wdbsgi, wdbsgr, wtfndt

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 217
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   !     convert run times from hspf internal format to wdm
   DO i = 1, 5
      rnstrt(i) = Sdatim(i)
      rnend(i) = Edatim(i)
   END DO
   rnstrt(6) = 0
   rnend(6) = 0
   CALL timhtw(Messu, Msgfl, rnstrt)
   CALL timhtw(Messu, Msgfl, rnend)

   !     check memn (wdm attribute = tstyp)
   saind = 1
   CALL wdbsgc(Wdmsfl, Volno, saind, i4, tstyp1, retcod)

   IF (retcod/=0) THEN
      !       error - attribute tstyp not found
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      sgrp = 100
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      !       attribute tstyp found - check it
   ELSE IF (tstyp/=Memn(1:4)) THEN
      !         error - dataset tstyp does not match input memn
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      chstr = Memn(1:4)
      CALL omstc(i4, chstr1)
      chstr = tstyp
      CALL omstc(i4, chstr1)
      sgrp = 99
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   !     check delt (wdm attributes = tcode and tsstep)
   saind = 17
   CALL wdbsgi(Wdmsfl, Volno, saind, i1, itmp, retcd1)
   tcode = itmp(1)

   saind = 33

   CALL wdbsgi(Wdmsfl, Volno, saind, i1, itmp, retcd2)
   tsstep = itmp(1)

   IF (retcd1/=0 .OR. retcd2/=0) THEN

      !       error - time step not valid, so dataset is not timeseries;
      !       assign dummy time step for subsequent checks
      tcode = 2
      tsstep = 60
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      sgrp = 102
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      !       dataset is a timeseries dataset - determine delt
   ELSE IF (tcode >= 2 .AND. tcode <= 5) THEN
      !         valid tcode
      Delt = tsstep * timfct(tcode)
   ELSE
      !         error - invalid tcode for hspf; must be min., hr., or day
      !         month ok for source
      !         assign dummy time step for subsequent checks
      tcode = 2
      tsstep = 60
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      sgrp = 101
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   !     check time span
   gpflg = 1
   CALL wtfndt(Wdmsfl, Volno, gpflg, tdsfrc, dsstrt, dsend, retcod)

   IF (Trflag == 0) THEN
      !       source dataset - compare time span of dataset to time span of run
      ok = 0
      IF (retcod == 0) THEN
         !         move run start time forward 1 'data' interval
         !          write(99,*) 'rnstrt',rnstrt
         CALL timadd(rnstrt, tcode, tsstep, i1, rnstrt)
         CALL ckdate(dsstrt, rnstrt, strtfg)
         CALL ckdate(rnend, dsend, endfg)
         IF (strtfg <= 0 .AND. endfg <= 0) ok = 1
      END IF
      IF (ok == 0) THEN
         !         error - run time span not within dataset time span
         !          write(99,*) dsstrt
         !          write(99,*) rnstrt
         !          write(99,*) strtfg
         !          write(99,*) rnend
         !          write(99,*) dsend
         !          write(99,*) endfg
         CALL omsti(Volno)
         CALL omsti(Memsb(2))
         sgrp = 103
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         !         missing data not fatal for ihm operation
         IF (Ihmfg == 1) THEN
            WRITE(99, *) "PROWDS:missing data IGNORE!", Wdmsfl, Volno
            Ecount = Ecount - 1
         END IF
      END IF
   ELSE
      !       target dataset - check access mode, write flag, and aggregation
      !       access mode
      chstr = Amdst
      Amdcd = chkstr(i4, i3, chstr1, Amdkw1)

      IF (Amdcd/=1 .AND. Amdcd/=3) THEN
         !         access mode is invalid for wdm
         CALL omsti(Volno)
         CALL omsti(Memsb(2))
         sgrp = 106
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      END IF

      IF (retcod == 0 .AND. Amdcd == 1) THEN
         CALL ckdate(dsend, rnstrt, errcod)
         IF (errcod > 0) THEN
            !           error - overwrite of data not allowed, but data are
            !           already present in dataset after run start time
            CALL omsti(Volno)
            CALL omsti(Memsb(2))
            sgrp = 109
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF

      !       check write flag
      saind = 35
      CALL wdbsgi(Wdmsfl, Volno, saind, i1, itmp, retcod)
      rwflag = itmp(1)
      IF (retcod == 0) THEN
         IF (rwflag == 1) THEN
            !           error - write not allowed to target dataset
            CALL omsti(Volno)
            CALL omsti(Memsb(2))
            sgrp = 104
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF

      !       aggregation
      IF (Gapst == "    ") THEN
         !         default: aggregation turned off
         aggrcd = 0
      ELSE IF (Gapst == "AGGR") THEN
         !         aggregate output data; will check for compatibility of
         !         time steps in subroutine pairs
         aggrcd = 1
      ELSE
         !         error in user-supplied input for aggregation keyword
         aggrcd = 0
         CALL omsti(Volno)
         CALL omsti(Memsb(2))
         sgrp = 149
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      END IF
      !       gapcd is used to 'carry' aggrcd since gapcd not needed for target
      Gapcd = aggrcd

      !       check vbtime
      saind = 85
      CALL wdbsgi(Wdmsfl, Volno, saind, i1, itmp, retcod)
      vbtime = itmp(1)

      IF (vbtime == 1) THEN
         !         constant time step, check tsstep, tcode
         !         and modify gapcd for use in pairs
         Gapcd = Gapcd + 2
         IF (mod(tsstep, conv(tcode)) == 0) THEN
            !           error
            CALL omsti(Volno)
            CALL omsti(Memsb(2))
            sgrp = 150
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF

      !       dont allow month timestep for target wdm dataset
      IF (tcode > 4) THEN
         !         error - invalid tcode for wdm target; must be min., hr., or day
         !         assign dummy time step for subsequent checks
         tcode = 2
         tsstep = 60
         CALL omsti(Volno)
         CALL omsti(Memsb(2))
         sgrp = 101
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      END IF
   END IF

   !     check units system of dataset and the user-supplied system
   ! thj this check is currently a dummy - no attribute 999 defined
   saind = 999
   CALL wdbsgi(Wdmsfl, Volno, saind, i1, itmp, retcod)
   untds = itmp(1)

   chstr = Syst
   untusr = chkstr(i4, i2, chstr1, Syskw1)

   errcod = 0
   IF (retcod == 0 .AND. untusr/=0) THEN
      !       dataset units valid & user units valid; error if different
      Unt = untds
      IF (untds/=untusr) errcod = 1
   ELSE IF (retcod == 0 .AND. untusr == 0) THEN
      !       dataset units valid & user units invalid; error if user not blank
      Unt = untds
      !         user string was invalid and not blank
      IF (Syst/="    ") errcod = 2
   ELSE IF (retcod/=0 .AND. untusr/=0) THEN
      !       dataset units invalid & user units valid; no error
      Unt = untusr
   ELSE IF (retcod/=0 .AND. untusr == 0) THEN
      !       dataset units invalid & user units invalid; error if user not blank
      Unt = 1
      !         user string was invalid and not blank
      IF (Syst/="    ") errcod = 3
   END IF
   IF (errcod/=0) THEN
      !       unit system error
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      CALL omsti(errcod)
      sgrp = 105
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   !     check kind (tsform) of dataset - if attribute not found, set
   !     kind = undefined
   saind = 84
   CALL wdbsgi(Wdmsfl, Volno, saind, i1, itmp, retcod)
   tsform = itmp(1)

   IF (retcod/=0 .OR. tsform < 1 .OR. tsform > 3) THEN
      !       error, tsform is not found or not valid for hspf
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      sgrp = 151
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      Kind = 3
   ELSE IF (tsform == 3) THEN
      !       point
      Kind = 1
   ELSE
      !       mean
      Kind = 2
   END IF

   IF (Trflag == 0) THEN
      !       check user-input for gapst; set gapcd
      IF (Gapst == "    ") THEN
         !         default to gap value of undefined
         Gapcd = 1
      ELSE
         chstr = Gapst
         Gapcd = chkstr(i4, i2, chstr1, Gapkw1)
         IF (Gapcd == 0) THEN
            !           error - invalid gap value requested - undefined assumed
            CALL omsti(Volno)
            CALL omsti(Memsb(2))
            sgrp = 107
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         ELSE
            Gapcd = Gapcd - 1
         END IF
      END IF

      !       check attribute tsfill; if it exists, use it, otherwise
      !       use value determined above from user-input
      saind = 32
      CALL wdbsgr(Wdmsfl, Volno, saind, i1, rtmp, retcod)
      tsfill = rtmp(1)

      IF (retcod == 0) THEN
         !         tsfill exists - compare tsfill to 0
         IF (tsfill < 0.001 .AND. tsfill > -0.001) THEN
            Gapcd = 0
         ELSE
            Gapcd = 1
         END IF
      END IF
   END IF

   !     check user-input 'data quality code'
   IF (Memsb(1) >= 0 .AND. Memsb(1) <= 31) THEN
      !       valid quality code found
      Qlfg = Memsb(1)
   ELSE
      !       error - invalid quality code
      Qlfg = 0
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      sgrp = 108
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

END SUBROUTINE prowds


!     3.5.2.2.3

SUBROUTINE wdmds(Msgfl, Messu, Wdmsfl, Volno, Memn, Memsb, Gapst, Gapkw1, Syst, Syskw1, Amdkw1, &
      & Amdst, Sdatim, Edatim, Trflag, Outlev, Maxttb, Ihmfg, Ecount, Num, Delt, Unt, &
      & Nts, Gapcd, Amdcd, Tabl, Tablr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     process a reference to a time series dataset in a wdm file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(INOUT) :: Wdmsfl
   INTEGER, INTENT(INOUT) :: Volno
   CHARACTER(6), INTENT(IN) :: Memn
   INTEGER, INTENT(IN), DIMENSION(2) :: Memsb
   CHARACTER(4), INTENT(IN) :: Gapst
   CHARACTER(1), INTENT(IN), DIMENSION(8) :: Gapkw1
   CHARACTER(4), INTENT(IN) :: Syst
   CHARACTER(1), INTENT(IN), DIMENSION(8) :: Syskw1
   CHARACTER(1), INTENT(IN), DIMENSION(12) :: Amdkw1
   CHARACTER(4), INTENT(IN) :: Amdst
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Trflag
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Maxttb
   INTEGER, INTENT(IN) :: Ihmfg
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Num
   INTEGER, INTENT(INOUT) :: Delt
   INTEGER, INTENT(OUT) :: Unt
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(INOUT) :: Gapcd
   INTEGER, INTENT(OUT) :: Amdcd
   INTEGER, INTENT(OUT), DIMENSION(10, Maxttb) :: Tabl
   REAL, INTENT(OUT), DIMENSION(10, Maxttb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - fortran unit number of HSPF message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     WDMSFL - watershed data management file unit number
   !     VOLNO  - wdm dataset number
   !     MEMN   - member name
   !     MEMSB  - member subscripts
   !     GAPST  - ???
   !     GAPKW1 - ???
   !     SYST   - ???
   !     SYSKW1 - ???
   !     AMDKW1 - access mode keyword library
   !     AMDST  - ???
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     TRFLAG - input(0) or output(1) flag
   !     OUTLEV - run interpreter output level
   !     ECOUNT - count(s) of specific errors
   !     MAXTTB - ???
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     NUM    - ???
   !     DELT   - simulation time interval in minutes
   !     UNT    - ???
   !     NTS    - ???
   !     GAPCD  - ???
   !     AMDCD  - ???
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     make this an argument eventually

   INTEGER :: defdsn, i, i1, ilen, kind, lrec, qlfg, retcod, sclu, sgrp, tcode, tgroup, tsbyr, &
         & tsform, tstep
   REAL :: defwdm
   CHARACTER(1), DIMENSION(8) :: memn1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, prowds, wdbcrl, wdbsac, wdbsai, wddsck, wddscl

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets
   !     12/2013 JLK added automatic creation of missing output datasets

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 217
   IF (Outlev > 6) WRITE(Messu, 99003)

   !     + + + OUTPUT FORMATS + + +
   99003 FORMAT(" BEGIN CHECKING/EXPANDING A WDMS FILE REFERENCE")

   Nts = 0
   !     initialize unt in case dataset not found in wdm file
   !     subroutine memts requires a valid value
   Unt = 0
   !     determine whether dataset exists in wdmsfl
   CALL wddsck(Wdmsfl, Volno, lrec, retcod)

   IF (retcod == -81 .AND. Trflag == 1) THEN
      !       dataset missing for an output dataset
      i1 = 1

      !       use of a template dataset not yet implemented
      defdsn = 0

      IF (defdsn > 0) THEN
         !         create it using template
         CALL wddscl(defwdm, defdsn, Wdmsfl, Volno, i1, retcod)
         !         indicate dataset created based on template

      ELSE
         !         default as well as possible
         CALL wdbcrl(Wdmsfl, Volno, i1, retcod)
         !         or could specify some details with WDLBAX

         !         add requirecd attributes

         !         use DELT to default TCODE(ID=17) and TSTEP(ID=33)
         IF (Delt == 1440) THEN
            !           daily
            tcode = 4
            tstep = 1
         ELSE IF (Delt < 60) THEN
            !           minutes
            tcode = 2
            tstep = Delt
         ELSE
            !           hours
            tcode = 3
            tstep = Delt / 60
         END IF
         i = 17
         CALL wdbsai(Wdmsfl, Volno, Msgfl, i, i1, tcode, retcod)
         i = 33
         CALL wdbsai(Wdmsfl, Volno, Msgfl, i, i1, tstep, retcod)

         !         TGROUP(ID=34) default to years
         i = 34
         tgroup = 6
         CALL wdbsai(Wdmsfl, Volno, Msgfl, i, i1, tgroup, retcod)

         !         TSBYR(ID=27) default to beginning of decade before start of run
         i = 27
         tsbyr = Sdatim(1) - mod(Sdatim(1), 10)
         CALL wdbsai(Wdmsfl, Volno, Msgfl, i, i1, tsbyr, retcod)

         !         TSFORM(ID=84) default to mean
         i = 84
         tsform = 1
         CALL wdbsai(Wdmsfl, Volno, Msgfl, i, i1, tsform, retcod)

         !         indicate default dataset created
         IF (Outlev > 3) WRITE(Messu, 99005) Volno, Wdmsfl
         99005 FORMAT("   MISSING DATASET", i6, " CREATED IN WDM FILE ON UNIT", i4)

      END IF

      !       update constituent
      READ(Memn, 99002) memn1(1:6)
      99002 FORMAT(6A1)
      memn1(7) = " "
      memn1(8) = " "
      !       TSTYPE(ID=1)
      i = 1
      ilen = 4
      CALL wdbsac(Wdmsfl, Volno, Msgfl, i, ilen, memn1, retcod)
      !       IDCONS
      i = 289
      ilen = 8
      CALL wdbsac(Wdmsfl, Volno, Msgfl, i, ilen, memn1, retcod)
      !       WRITE(MESSU,*) 'updated constitutent to <' // MEMN // '>',RETCOD
   END IF

   IF (retcod == 0) THEN
      !       dataset exists - process it

      CALL prowds(Msgfl, Messu, Wdmsfl, Volno, Memn, Memsb, Syst, Gapst, Amdst, Sdatim, Edatim, &
            & Trflag, Syskw1, Amdkw1, Gapkw1, Ihmfg, Ecount, Delt, Unt, kind, Gapcd, Amdcd, &
            & qlfg)

      Num = Volno
      Nts = 1
      READ(Memn, 99001)(Tabl(i, Nts), i = 1, 2)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a4, a2)
      Tabl(3, Nts) = qlfg
      Tabl(4, Nts) = Memsb(2)
      Tabl(5, Nts) = 0
      Tabl(6, Nts) = kind
      Tablr(8, Nts) = 0.0
      Tablr(9, Nts) = 1.0
   ELSE
      !       error - dataset does not exist
      CALL omsti(Volno)
      CALL omsti(Memsb(2))
      sgrp = 98
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   IF (Outlev > 6) WRITE(Messu, 99004)
   99004 FORMAT(" END CHECKING/EXPANDING A WDMS FILE REFERENCE")

END SUBROUTINE wdmds
