SUBROUTINE ppirrg(Msgfl, Nopns, Opntab)
   USE hspf_irrigation_state, ONLY: &
         irvadd, &
         irmadd, &
         irwadd, &
         irdadd, &
         irsadd, &
         irosv
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize irrigation common block and OSV addresses.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Nopns
   INTEGER, INTENT(IN), DIMENSION(20, Nopns) :: Opntab

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - unit number of message wdm file
   !     NOPNS  - number of operations in run
   !     OPNTAB - table of operation information

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1, mosv
   CHARACTER(6), SAVE :: rchtyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chk, clen, cont, initfg, ipkadd, ipradd, irchno, irosvk, key, offset, omcode, &
         osvkst, prev, sclu, sgrp, sopno, topno
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, mosv/1, 500/
   DATA rchtyp/"RCHRES"/

   !  + + + EXTERNALS + + +
   EXTERNAL getosv, putosv, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 313

   !     first read in key addresses

   sgrp = 1
   initfg = 1
   clen = 70
   CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99001) ipradd, ipkadd, IRvadd, IRmadd, IRwadd, IRdadd, IRsadd

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(10I10)

   !     now loop through all operations to set osv keys

   DO topno = 1, Nopns

      omcode = Opntab(4, topno)
      IF (omcode == 1) THEN
         !         operation is a perlnd - process

         !         fetch source reach number from perlnd osv
         chk = int((ipradd - 1) / 500) + 1
         osvkst = Opntab(7, topno)
         key = osvkst + chk - 1
         CALL getosv(key, key, mosv, IRosv)
         offset = ipradd - 500 * (chk - 1)
         irchno = IRosv(offset)

         IF (irchno >= 1) THEN
            !           source reach is specified

            !           check to see if source reach is active
            sopno = opnno(rchtyp, irchno, irchno, Nopns, Opntab, i1, Nopns)
            IF (sopno >= 1) THEN
               !             source reach is active

               !             set perlnd osv key for source reach
               irosvk = Opntab(7, sopno)

               !             check to see if same osv chunk for osv key
               prev = chk
               chk = int((ipkadd - 1) / 500) + 1
               IF (chk/=prev) THEN
                  !               osv key in different osv chunk - get it
                  key = irosvk + chk - 1
                  CALL getosv(key, key, mosv, IRosv)
               END IF

               !             now place key in perlnd osv and save
               offset = ipkadd - 500 * (chk - 1)
               IRosv(offset) = irosvk
               CALL putosv(key, key, mosv, IRosv)
            END IF
         END IF
      END IF
   END DO

END SUBROUTINE ppirrg


SUBROUTINE pirrig
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_cplpw, ONLY: &
         agws, &
         arzi, &
         awc, &
         capris, &
         crdep, &
         crdepm, &
         crpawd, &
         crpdat, &
         crprdp, &
         crpstg, &
         datim, &
         dayfg, &
         delt, &
         fdcap, &
         fldcap, &
         gwel, &
         gwvs, &
         hwtfg, &
         ifws, &
         irafac, &
         irawd, &
         irawdm, &
         irdate, &
         irdraw, &
         irdura, &
         ireff, &
         iropfg, &
         irosvk, &
         irrapp, &
         irrate, &
         irrdem, &
         irrgfg, &
         irrinp, &
         irrsrc, &
         irrtgt, &
         irshrt, &
         lelv, &
         llgws, &
         lzs, &
         messu, &
         msgfl, &
         ncrp, &
         nday, &
         ndays, &
         nsked, &
         nxtmon, &
         pcw, &
         pgw, &
         rzws, &
         rzwsc, &
         selv, &
         soild, &
         surs, &
         szonfg, &
         tgws, &
         uelv, &
         ulgws, &
         upgw, &
         uzs, &
         vawdfg, &
         vcrdfg, &
         wiltp, &
         wiltpt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate irrigation demand, actual application, and, as
   !     necessary, withdraw it from the designated source.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64), DIMENSION(3) :: avail
   REAL :: critel, r, rchdem, remdem, rshort, subdem, totfrc
   INTEGER :: donefg, i, isrc, lev, levfg
   REAL(KIND=REAL64) :: rchavl, rchwdl
   REAL, DIMENSION(3) :: srcdem

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pirawd, pirgtr, pirskd, pirstr, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate irrigation demand

   IF (IRrgfg == 1) THEN
      !       irrigation demand is input as a timeseries
      IRrdem = IRrinp
   ELSE IF (IRrgfg == 2) THEN
      !       irrigation demand is based on allowable water depletion
      CALL pirawd(SZonfg, VCrdfg, VAwdfg, DAtim, MEssu, MSgfl, NDay, DAyfg, NXtmon, NDays, CRdepm, &
            IRawdm, NCrp, CRpdat, CRpstg, CRpawd, CRprdp, SOild, WIltp, WIltpt, FLdcap, &
            FDcap, AWc, HWtfg, IRopfg, SUrs, UZs, IFws, LZs, GWel, SElv, UElv, LElv, UPgw, &
            PGw, PCw, AGws, TGws, ULgws, LLgws, IReff, ARzi, CRdep, IRawd, RZwsc, RZws, &
            IRrdem, subdem)
   ELSE IF (IRrgfg == 3) THEN
      !       irrigation demand is scheduled
      CALL pirskd(DAtim, DElt, NDay, NSked, IRdate, IRdura, IRrate, IRrdem)
   END IF

   !     reset current withdrawal and shortfall
   i = 4
   r = 0.0
   CALL zipr(i, r, IRdraw)
   i = 6
   CALL zipr(i, r, IRrapp)
   IRshrt = 0.0
   rchdem = 0.0

   IF (IRrdem > 0.0) THEN
      !       draw from stated sources

      !       determine water available from each source
      !       available imports are considered infinite
      avail(1) = 1.0E20
      !       groundwater limited to active storage
      avail(2) = TGws

      IF (IRosvk >= 1) THEN
         !         check reach to determine current volume and committed withdrawals
         CALL pirgtr(IRosvk, rchavl, rchwdl, rchdem, rshort)
         !         all uncommitted water above minimum is available
         IF ((rchavl > 0.0) .AND. (IRafac > 0.0)) THEN
            !           some available water is not yet committed
            avail(3) = rchavl / IRafac
         ELSE
            !           no further uncommitted water available
            avail(3) = 0.0
         END IF
      ELSE
         !         no active reach specified
         avail(3) = 0.0
      END IF

      !       check each source at each level
      remdem = IRrdem
      donefg = 0
      lev = 0
      50 lev = lev + 1

      !         calculate initial demands for each source at this level
      DO isrc = 1, 3
         IF (IRrsrc(isrc, lev) > 0.0) THEN
            !             there is a demand for this source at this level
            srcdem(isrc) = IRrsrc(isrc, lev) * remdem
         ELSE
            !             no demand for this source at this level
            srcdem(isrc) = 0.0
         END IF
      END DO

      !         now satisfy all demands that can be met at this level
      levfg = 0
      Loop_1_1: DO

         !           get water from all specified sources at this level
         totfrc = 0.0
         DO isrc = 1, 3
            IF (srcdem(isrc) > 0.0) THEN
               !               try to satisfy the demand for this source at this level
               IF (srcdem(isrc) <= avail(isrc)) THEN
                  !                 can satisfy in full
                  IRdraw(isrc) = IRdraw(isrc) + srcdem(isrc)
                  remdem = remdem - srcdem(isrc)
                  avail(isrc) = avail(isrc) - srcdem(isrc)
                  totfrc = totfrc + IRrsrc(isrc, lev)
               ELSE
                  !                 take all available
                  !                   compute reach shortfall
                  IF (isrc == 3) rshort = REAL(rshort + (srcdem(isrc) - avail(isrc)) * IRafac, KIND&
                        =KIND(rshort))
                  IRdraw(isrc) = REAL(IRdraw(isrc) + avail(isrc), KIND=KIND(IRdraw(isrc)))
                  remdem = REAL(remdem - avail(isrc), KIND=KIND(remdem))
                  avail(isrc) = 0.0
               END IF
               !                 set reach demand
               IF (isrc == 3) rchdem = rchdem + srcdem(isrc) * IRafac
            END IF
         END DO

         IF (remdem < 0.0001) THEN
            !             demand fulfilled
            donefg = 1
            levfg = 1
         ELSE IF (totfrc == 0) THEN
            !             no other sources with available water at this level
            levfg = 1
         ELSE
            !             reset demands
            DO isrc = 1, 3
               IF (avail(isrc) <= 0.0) THEN
                  !                 no water remains for this source
                  srcdem(isrc) = 0.0
               ELSE IF (IRrsrc(isrc, lev) > 0.0) THEN
                  !                 get prorated fraction of remaining demand from source
                  srcdem(isrc) = IRrsrc(isrc, lev) / totfrc * remdem
               END IF
            END DO
         END IF

         !         end loop on sources for this level
         IF (levfg/=0) THEN

            !       end loop on levels
            IF ((lev < 3) .AND. (donefg == 0)) GOTO 50

            !       update internal storages
            IF (IRdraw(2) > 0.0) THEN
               !         water was drawn from groundwater
               TGws = TGws - IRdraw(2)
               AGws = AGws - IRdraw(2)
               !           no more active storage
               IF (AGws < 0.0) AGws = 0.0
               GWvs = GWvs - IRdraw(2)
               !           no more wedge storage
               IF (GWvs < 0.0) GWvs = 0.0
            END IF
            IF ((rchdem > 0.0) .AND. (IRosvk >= 1)) THEN
               !         water was demanded from an active rchres
               rchwdl = rchwdl + IRdraw(3) * IRafac
               CALL pirstr(IRosvk, rchwdl, rchdem, rshort)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   !     final accounting
   IRrapp(6) = IRdraw(1) + IRdraw(2) + IRdraw(3)
   IF (IRrdem > IRrapp(6)) THEN
      !       there was a shortfall
      IRshrt = IRrdem - IRrapp(6)
      !         close enough
      IF (IRshrt <= 0.001) IRshrt = 0.0
   ELSE
      !       all demand was satisfied
      IRshrt = 0.0
   END IF

   !     finally calculate actual application to each soil zone

   IF ((HWtfg == 1) .AND. (IRopfg == 1)) THEN
      !       check that water table is high enough to make soil application
      critel = SElv - CRdep - CApris
      IF (GWel < critel) THEN
         !         water table too low to use subirrigation - all water goes to gw
         IRrapp(5) = IRrapp(6)
         !         apply gw directly, then use user fractions for remainder
      ELSE IF (subdem < IRrapp(6)) THEN
         !           there is enough available water to exceed subsurface demand
         IRrapp(5) = subdem
         DO i = 1, 5
            IRrapp(i) = IRrapp(i) + (IRrapp(6) - subdem) * IRrtgt(i)
         END DO
      ELSE
         !           not enough water available to reach critical elevation
         !           all goes to gw
         IRrapp(5) = IRrapp(6)
      END IF
   ELSE
      !       apply user fractions normally
      DO i = 1, 5
         IRrapp(i) = IRrapp(6) * IRrtgt(i)
      END DO
   END IF

END SUBROUTINE pirrig


SUBROUTINE pirskd(Datim, Delt, Nday, Nsked, Irdate, Irdura, Irrate, Irrdem)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine irrigation demand based on user-specified
   !     schedule.  Annual events may not cross a year boundary.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN) :: Delt
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   INTEGER, INTENT(IN) :: Nsked
   INTEGER, INTENT(IN), DIMENSION(5, Nsked) :: Irdate
   INTEGER, INTENT(IN), DIMENSION(Nsked) :: Irdura
   REAL, INTENT(IN), DIMENSION(Nsked) :: Irrate
   REAL, INTENT(INOUT) :: Irrdem

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATIM  - date and time of day
   !     DELT   - time step of run in minutes
   !     NDAY   - number of days in each month
   !     NSKED  - number of scheduled irrigation applications
   !     IRDATE - date of each scheduled application
   !     IRDURA - duration of each application in minutes
   !     IRRATE - application rate in inches/hr
   !     IRRDEM - irrigation demand

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dmin, i, idelt, n
   INTEGER, DIMENSION(5) :: ldate

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, diftim

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Irrdem = 0.0

   DO i = 1, Nsked
      n = 5
      CALL copyi(n, Irdate(1, i), ldate)

      !         annual event
      IF (ldate(1) == 0) ldate(1) = Datim(1)

      !       determine time difference to current date
      CALL diftim(ldate, Datim, Nday, dmin)
      idelt = INT(Delt, KIND=KIND(idelt))
      n = max(idelt, Irdura(i))
      !         in middle of application
      IF ((dmin >= 0) .AND. (dmin < n)) Irrdem = Irrdem + Irrate(i)
   END DO

END SUBROUTINE pirskd


SUBROUTINE pirgtr(Irosvk, Rchavl, Rchwdl, Rchdem, Rshort)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_irrigation_state, ONLY: &
         irvadd, &
         irmadd, &
         irwadd, &
         irdadd, &
         irsadd, &
         irosv, &
         irosvr, &
         irosvd
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Retrieve storage and irrigation withdrawal commitments from
   !     RCHRES OSV.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Irosvk
   REAL(KIND=REAL64), INTENT(INOUT) :: Rchavl
   REAL(KIND=REAL64), INTENT(INOUT) :: Rchwdl
   REAL, INTENT(OUT) :: Rchdem
   REAL, INTENT(OUT) :: Rshort

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IROSVK - OSV file key for source RCHRES
   !     RCHAVL - volume in RCHRES available for irrigation withdrawal
   !     RCHWDL - volume of water that RCHRES has committed for
   !              withdrawals so far this interval
   !     RCHDEM - volume of water that has been demanded from RCHRES so
   !              far this interval
   !     RSHORT - volume of shortage of irrigation withdrawals so far this
   !              interval

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: mosv

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chunk, key, offset, prev
   REAL(KIND=REAL64) :: rchmin, rchvol

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA mosv/500/

   !  + + + EXTERNALS + + +
   EXTERNAL getosv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Irosvk > 0) THEN
      !       source reach is active - check for supply and previous commitments

      !       supply
      chunk = int((IRvadd - 1) / 500) + 1
      key = Irosvk + chunk - 1
      CALL getosv(key, key, mosv, IRosv)
      offset = IRvadd - 500 * (chunk - 1)
      offset = (offset - 1) / 2 + 1
      rchvol = IRosvd(offset)

      !       minimum volume that cannot be withdrawn for irrigation
      prev = chunk
      chunk = int((IRmadd - 1) / 500) + 1
      IF (chunk/=prev) THEN
         !         min volume in different osv chunk - get it
         key = Irosvk + chunk - 1
         CALL getosv(key, key, mosv, IRosv)
      END IF
      offset = IRmadd - 500 * (chunk - 1)
      offset = (offset - 1) / 2 + 1
      rchmin = IRosvd(offset)

      !       committed withdrawal so far
      prev = chunk
      chunk = int((IRwadd - 1) / 500) + 1
      IF (chunk/=prev) THEN
         !         withdrawal in different osv chunk - get it
         key = Irosvk + chunk - 1
         CALL getosv(key, key, mosv, IRosv)
      END IF
      offset = IRwadd - 500 * (chunk - 1)
      offset = (offset - 1) / 2 + 1
      Rchwdl = IRosvd(offset)

      !       determine total available volume
      Rchavl = rchvol - rchmin - Rchwdl
      !         none available
      IF (Rchavl < 0.0) Rchavl = 0.0

      !       total demand so far
      prev = chunk
      chunk = int((IRdadd - 1) / 500) + 1
      IF (chunk/=prev) THEN
         !         total demand in different osv chunk - get it
         key = Irosvk + chunk - 1
         CALL getosv(key, key, mosv, IRosv)
      END IF
      offset = IRdadd - 500 * (chunk - 1)
      Rchdem = IRosvr(offset)

      !       shortage so far
      prev = chunk
      chunk = int((IRsadd - 1) / 500) + 1
      IF (chunk/=prev) THEN
         !         shortage in different osv chunk - get it
         key = Irosvk + chunk - 1
         CALL getosv(key, key, mosv, IRosv)
      END IF
      offset = IRsadd - 500 * (chunk - 1)
      Rshort = IRosvr(offset)
   ELSE
      !       rchres not active - no supply
      Rchavl = 0.0
      Rchwdl = 0.0
   END IF

END SUBROUTINE pirgtr


SUBROUTINE pirstr(Irosvk, Rchwdl, Rchdem, Rshort)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_irrigation_state, ONLY: &
         irwadd, &
         irdadd, &
         irsadd, &
         irosv, &
         irosvr, &
         irosvd
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Set new value of water committed for withdrawals in RCHRES OSV.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Irosvk
   REAL(KIND=REAL64), INTENT(IN) :: Rchwdl
   REAL, INTENT(IN) :: Rchdem
   REAL, INTENT(IN) :: Rshort

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IROSVK - OSV file key for source RCHRES
   !     RCHWDL - volume of water that RCHRES has committed for
   !              withdrawals so far this interval
   !     RCHDEM - volume of water that has been demanded from RCHRES so
   !              far this interval
   !     RSHORT - volume of shortage of irrigation withdrawals so far this
   !              interval

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: mosv

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chunk, key, offset, prev

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA mosv/500/

   !  + + + EXTERNALS + + +
   EXTERNAL getosv, putosv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Irosvk > 0) THEN
      !       source reach is active

      !       set new value of cumulative withdrawal in rchres osv
      chunk = int((IRwadd - 1) / 500) + 1
      key = Irosvk + chunk - 1
      CALL getosv(key, key, mosv, IRosv)
      offset = IRwadd - 500 * (chunk - 1)
      offset = (offset - 1) / 2 + 1
      IRosvd(offset) = Rchwdl

      !       set new value of cumulative demand in rchres osv
      prev = chunk
      chunk = int((IRdadd - 1) / 500) + 1
      IF (chunk/=prev) THEN
         !         write old chunk and fetch new chunk
         CALL putosv(key, key, mosv, IRosv)
         key = Irosvk + chunk - 1
         CALL getosv(key, key, mosv, IRosv)
      END IF
      offset = IRdadd - 500 * (chunk - 1)
      IRosvr(offset) = Rchdem

      !       set new value of cumulative shortage in rchres osv
      prev = chunk
      chunk = int((IRsadd - 1) / 500) + 1
      IF (chunk/=prev) THEN
         !         write old chunk and fetch new chunk
         CALL putosv(key, key, mosv, IRosv)
         key = Irosvk + chunk - 1
         CALL getosv(key, key, mosv, IRosv)
      END IF
      offset = IRsadd - 500 * (chunk - 1)
      IRosvr(offset) = Rshort
      CALL putosv(key, key, mosv, IRosv)
   ELSE
      !       error - program bug - source rchres not active
      WRITE(*, *) "BUG IN OSV KEY FOR RCHRES IRRIGATION WITHDRAWAL"
      STOP 1
   END IF

END SUBROUTINE pirstr


SUBROUTINE pirstf(Irflag)
   USE hspf_irrigation_state, ONLY: &
         irrwfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Set global irrigation flag

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Irflag

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IROSVK - global irrigation flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IRrwfg = Irflag

END SUBROUTINE pirstf


SUBROUTINE pirgtf(Irflag)
   USE hspf_irrigation_state, ONLY: &
         irrwfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Set global irrigation flag

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: Irflag

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IROSVK - global irrigation flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Irflag = IRrwfg

END SUBROUTINE pirgtf


SUBROUTINE pirawd(Szonfg, Vcrdfg, Vawdfg, Datim, Messu, Msgfl, Nday, Dayfg, Nxtmon, Ndays, Crdepm, &
      Irawdm, Ncrp, Crpdat, Crpstg, Crpawd, Crprdp, Soild, Wiltp, Wiltpt, Fldcap, &
      Fdcap, Awc, Hwtfg, Iropfg, Surs, Uzs, Ifws, Lzs, Gwel, Selv, Uelv, Lelv, Upgw, &
      Pgw, Pcw, Agws, Tgws, Ulgws, Llgws, Ireff, Arzi, Crdep, Irawd, Rzwsc, Rzws, &
      Irrdem, Subdem)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine irrigation demand based on a crop demand algorithm based
   !     on the AFSIRS model.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Szonfg
   INTEGER, INTENT(IN) :: Vcrdfg
   INTEGER, INTENT(IN) :: Vawdfg
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN), DIMENSION(12) :: Crdepm
   REAL, INTENT(IN), DIMENSION(12) :: Irawdm
   INTEGER, INTENT(IN) :: Ncrp
   INTEGER, INTENT(IN), DIMENSION(4, Ncrp) :: Crpdat
   REAL, INTENT(IN), DIMENSION(4, Ncrp) :: Crpstg
   REAL, INTENT(IN), DIMENSION(4, Ncrp) :: Crpawd
   REAL, INTENT(IN), DIMENSION(2, Ncrp) :: Crprdp
   REAL, INTENT(IN), DIMENSION(4) :: Soild
   REAL, INTENT(IN) :: Wiltp
   REAL, INTENT(IN), DIMENSION(4) :: Wiltpt
   REAL, INTENT(IN) :: Fldcap
   REAL, INTENT(IN), DIMENSION(4) :: Fdcap
   REAL, INTENT(IN), DIMENSION(4) :: Awc
   INTEGER, INTENT(IN) :: Hwtfg
   INTEGER, INTENT(IN) :: Iropfg
   REAL, INTENT(IN) :: Surs
   REAL, INTENT(IN) :: Uzs
   REAL, INTENT(IN) :: Ifws
   REAL, INTENT(IN) :: Lzs
   REAL, INTENT(IN) :: Gwel
   REAL, INTENT(IN) :: Selv
   REAL, INTENT(IN) :: Uelv
   REAL, INTENT(IN) :: Lelv
   REAL, INTENT(IN) :: Upgw
   REAL, INTENT(IN) :: Pgw
   REAL, INTENT(IN) :: Pcw
   REAL, INTENT(IN) :: Agws
   REAL, INTENT(IN) :: Tgws
   REAL, INTENT(IN) :: Ulgws
   REAL, INTENT(IN) :: Llgws
   REAL, INTENT(IN) :: Ireff
   REAL, INTENT(IN) :: Arzi
   REAL, INTENT(INOUT) :: Crdep
   REAL, INTENT(INOUT) :: Irawd
   REAL, INTENT(INOUT) :: Rzwsc
   REAL, INTENT(INOUT) :: Rzws
   REAL, INTENT(OUT) :: Irrdem
   REAL, INTENT(INOUT) :: Subdem

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SZONFG - flag indicating whether soil parameters vary by soil zone
   !     VCRDFG - flag indicating if crop root depth varies monthly or seasonally
   !     VAWDFG - flag indicating if allowable water depletion varies monthly
   !              or seasonally
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - unit number of message wdm file
   !     NDAY   - number of days in each month
   !     DAYFG  - flag for first day or day change
   !     NXTMON - next calendar month
   !     NDAYS  - no. of days in this month
   !     CRDEPM - monthly crop root depth
   !     IRAWDM - monthly allowable water depletion
   !     NCRP   - number of crops per year
   !     CRPDAT - month/day of planting and harvesting for each crop
   !     CRPSTG - fractions of season comprising each stage
   !     CRPAWD - allowable water depletion for each crop stage
   !     CRPRDP - crop root depth for beginning and end of each season
   !     SOILD  - depth of soil layers
   !     WILTP  - wilting point for all soil layers (depth/depth)
   !     WILTPT - wilting point for each soil layer (depth)
   !     FLDCAP - field capacity for all soil layers
   !     FDCAP  - field capacity for each soil layer
   !     AWC    - available water capacity for each soil layer
   !     HWTFG  - flag indicating whether high water table algorithms used
   !     IROPFG - flag indication irrigation type: 1=subsurface, 0=normal
   !     SURS   - surface storage
   !     UZS    - upper zone storage
   !     IFWS   - interflow storage
   !     LZS    - lower zone storage
   !     GWEL   - groundwater elevation
   !     SELV   - surface elevation
   !     UELV   - upper influence elevation
   !     LELV   - lower influence elevation
   !     UPGW   - upper layer porosity for gravity water
   !     PGW    - lower layer porosity for gravity water
   !     PCW    - porosity for cohesion water
   !     AGWS   - active gw storage
   !     TGWS   - total gw storage above datum
   !     ULGWS  - active gw storage when water is at uelv
   !     LLGWS  - active gw storage when water is at lelv
   !     IREFF  - irrigation efficiency
   !     ARZI   - irrigation areal fraction
   !     CRDEP  - crop root depth
   !     IRAWD  - allowable water depletion
   !     RZWSC  - root zone water storage capacity
   !     RZWS   - root zone water storage
   !     IRRDEM - irrigation demand
   !     SUBDEM - for subirrigation, application needed to reach critical
   !              elevation

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: afdcap, awiltp, botfrc, crdelv, crgws, cumdep, frac, minws, nir, stgfrc, subelv
   INTEGER :: botlay, day, icrop, lay, mon, seastg, sgflag

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL crpsel, stgsel

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   mon = Datim(2)
   day = Datim(3)

   Subdem = 0.0
   sgflag = 0

   !     determine if currently within an irrigation season
   CALL crpsel(mon, day, Crpdat, Ncrp, icrop)

   !     update monthly and seasonal values
   IF (Dayfg == 1) THEN
      !       it is the first interval of the day

      IF ((Vcrdfg == 2) .OR. (Vawdfg == 2)) THEN
         !         get current values of crop root depth and allowable water depletion

         !           determine stage and fraction of current season
         IF (icrop >= 1) CALL stgsel(Ncrp, icrop, Datim, Messu, Msgfl, Nday, Crpdat, Crpstg, &
               seastg, stgfrc)
      END IF

      IF (Vcrdfg == 1) THEN
         !         monthly crop root depth
         Crdep = dayval(Crdepm(mon), Crdepm(Nxtmon), day, Ndays)
      ELSE IF (Vcrdfg == 2) THEN
         !         seasonal crop root depth
         IF (icrop == 0) THEN
            !           not in crop season
            Crdep = 0.0
            !           get crop stage value
         ELSE IF (seastg == 1) THEN
            !             first stage
            Crdep = Crprdp(1, icrop)
         ELSE IF (seastg == 2) THEN
            !             second stage
            Crdep = Crprdp(1, icrop) + stgfrc * (Crprdp(2, icrop) - Crprdp(1, icrop))
         ELSE
            !             third or fourth stage
            Crdep = Crprdp(2, icrop)
         END IF
      END IF

      IF (Vawdfg == 1) THEN
         !         monthly allowable water depletion
         Irawd = dayval(Irawdm(mon), Irawdm(Nxtmon), day, Ndays)
      ELSE IF (Vawdfg == 2) THEN
         !         seasonal allowable water depletion
         IF (icrop == 0) THEN
            !           not in crop season
            Irawd = 0.0
         ELSE
            !           get crop stage value
            Irawd = Crpawd(seastg, icrop)
         END IF
      END IF
   END IF

   IF (icrop == 0) THEN
      !       no active crop
      Irrdem = 0.0
   ELSE
      !       must compute crop demand

      !       determine deepest soil layer reached by root zone
      cumdep = 0.0
      lay = 0
      botlay = 0
      Loop_1_2: DO
         lay = lay + 1
         cumdep = cumdep + Soild(lay)
         IF (Crdep <= cumdep) THEN
            !           found bottom layer
            botlay = lay
            botfrc = (Crdep - cumdep + Soild(lay)) / Soild(lay)
         END IF
         IF ((botlay/=0) .OR. (lay >= 4)) THEN

            IF (botlay == 0) THEN
               !         root zone extends beyond bottom of groundwater zone
               botlay = 4
               botfrc = 1.0
            END IF

            !       compute root zone water storage capacity and aggregate field capacity

            IF (Szonfg == 0) THEN
               !         soil parameters same for all soil layers
               afdcap = Fldcap * Crdep
               awiltp = Wiltp * Crdep
               Rzwsc = Awc(1) * Crdep + awiltp
            ELSE
               !         soil parameters vary by soil layer
               afdcap = 0.0
               awiltp = 0.0
               Rzwsc = 0.0
               lay = 0
               Loop_2_1: DO
                  lay = lay + 1
                  IF (lay < botlay) THEN
                     !             count full layer depth
                     afdcap = afdcap + Fdcap(lay) * Soild(lay)
                     awiltp = awiltp + Wiltpt(lay)
                     Rzwsc = Rzwsc + Awc(lay) * Soild(lay) + Wiltpt(lay)
                  ELSE
                     !             only count part of layer in root zone
                     afdcap = afdcap + botfrc * Fdcap(lay) * Soild(lay)
                     awiltp = awiltp + botfrc * Wiltpt(lay)
                     Rzwsc = Rzwsc + botfrc * Awc(lay) * Soild(lay) + botfrc * Wiltpt(lay)
                  END IF
                  IF (lay >= botlay) EXIT Loop_2_1
               END DO Loop_2_1
            END IF

            !       compute current root zone water storage
            IF (Hwtfg/=0) THEN
               !         high water table on - look at elevations
               crdelv = Selv - Crdep
               Rzws = Surs
               IF (crdelv > Uelv) THEN
                  !           only part of upper and interflow storage available
                  IF (Gwel > Uelv) THEN
                     !             upper zone (and assume interflow) storage all above gw
                     IF (Gwel >= Selv) THEN
                        !               dummy fraction
                        frac = 1.0
                     ELSE
                        !               compute fraction
                        frac = Crdep / (Selv - Gwel)
                     END IF
                     !               gw reaches root zone - all available
                     IF (frac > 1.0) frac = 1.0
                  ELSE
                     !             upper zone (and assume interflow) storage fully distributed
                     frac = Crdep / (Selv - Uelv)
                  END IF
                  Rzws = Rzws + (Uzs + Ifws) * frac
               ELSE
                  !           all of upper and interflow storage available
                  Rzws = Rzws + Uzs + Ifws
               END IF
               IF (crdelv > Lelv) THEN
                  !           only part of lower storage available
                  IF (Gwel > Lelv) THEN
                     !             lower zone storage all above gw
                     IF (Gwel >= Selv) THEN
                        !               dummy fraction
                        frac = 1.0
                     ELSE
                        !               compute fraction
                        frac = Crdep / (Selv - Gwel)
                     END IF
                     !               gw reaches root zone - all available
                     IF (frac > 1.0) frac = 1.0
                  ELSE
                     !             lower zone storage fully distributed
                     frac = Crdep / (Selv - Lelv)
                  END IF
                  Rzws = Rzws + Lzs * frac
               ELSE
                  !           all of lower storage available
                  Rzws = Rzws + Lzs
               END IF
               IF (Gwel > crdelv) THEN
                  !           groundwater reaches root zone

                  !           no basic irrigation if groundwater reaches root zone
                  !@@@            SGFLAG= 1

                  !           compute water required to reach root zone
                  IF (crdelv >= Uelv) THEN
                     crgws = Ulgws - Ifws - Uzs + (crdelv - Uelv) * Upgw
                  ELSE IF (crdelv >= Lelv) THEN
                     crgws = Llgws + (crdelv - Lelv) * Pcw
                  ELSE
                     crgws = crdelv * (Pcw + Pgw)
                  END IF

                  !           add water to root zone storage
                  Rzws = Rzws + (Tgws - crgws)
               END IF
               !         normal hydrology - use layer depths
            ELSE IF (botlay == 1) THEN
               !           surface layer only - assume all surface storage in root zone
               Rzws = Surs
            ELSE IF (botlay == 2) THEN
               !           root zone extends into upper zone
               Rzws = Surs + botfrc * (Uzs + Ifws)
            ELSE IF (botlay == 3) THEN
               !           root zone extends into lower zone
               Rzws = Surs + Uzs + Ifws + botfrc * Lzs
            ELSE
               !           root zone extends into groundwater zone
               Rzws = Surs + Uzs + Ifws + Lzs
               !             entire active groundwater zone within root zone
               IF (botfrc >= 1.0) Rzws = Rzws + Agws
            END IF

            !       adjust for areal fraction
            Rzws = Rzws * Arzi
            Rzwsc = Rzwsc * Arzi
            awiltp = awiltp * Arzi
            afdcap = afdcap * Arzi

            !       compute the minimum water storage above which no irrigation
            !       is needed
            minws = (Rzwsc - awiltp) * (1.0 - Irawd) + awiltp
            !      write (99,*) 'RZWSC AWILTP AFDCAP ARZI MINWS',
            !     $              RZWSC,AWILTP,AFDCAP,ARZI,MINWS

            IF (Surs > 0.0) THEN
               !         no basic irrigation if water standing on surface
               !@@@          SGFLAG= 1
            END IF

            !       determine basic net irrigation demand
            IF ((sgflag == 1) .OR. (Rzws >= minws)) THEN
               !         no basic irrigation occurs
               nir = 0.0
            ELSE
               !         compute basic net demand
               nir = afdcap - Rzws
            END IF

            IF ((Hwtfg == 1) .AND. (Iropfg == 1)) THEN
               !         check elevation for subsurface irrigation
               subelv = Selv - Crdep
               IF (Gwel < subelv) THEN
                  !           gw below root zone - add water to make gw rise
                  IF (subelv < Lelv) THEN
                     !             entire rise takes place in groundwater region
                     Subdem = (subelv - Gwel) * (Pcw + Pgw)
                  ELSE IF (subelv < Uelv) THEN
                     !             rise extends into lower region
                     IF (Gwel < Lelv) THEN
                        !               rise begins in groundwater region
                        Subdem = (Lelv - Gwel) * (Pcw + Pgw) + (subelv - Lelv) * Pgw
                     ELSE
                        !               entire rise takes place in lower region
                        Subdem = (subelv - Gwel) * Pgw
                     END IF
                     !             rise extends into upper region
                  ELSE IF (Gwel < Lelv) THEN
                     !               rise begins in groundwater region
                     Subdem = (Lelv - Gwel) * (Pcw + Pgw) + (Uelv - Lelv) * Pgw + (subelv - Uelv) &
                           * Upgw
                  ELSE IF (Gwel < Uelv) THEN
                     !               rise begins in lower region
                     Subdem = (Uelv - Gwel) * Pgw + (subelv - Uelv) * Upgw
                  ELSE
                     !               entire rise takes place in upper region
                     Subdem = (subelv - Gwel) * Upgw
                  END IF
               END IF
            END IF

            !       finally compute gross demand
            Irrdem = nir / Ireff + Subdem
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   !ccc      I0= 0
   !ccc      R1= 4.0*UZSN+ 2.5*LZSN
   !ccc      R2= R1- RZWSC
   !ccc      R3= UZS+ LZS- RZWS
   !ccc      write (99,3000) (DATIM(I),I=1,4),I0,RZWS,RZWSC,MINWS
   !ccc 3000 FORMAT (6X,I4,4I3,3(2X,G12.5))

END SUBROUTINE pirawd


SUBROUTINE stgsel(Ncrp, Icrop, Datim, Messu, Msgfl, Nday, Crpdat, Crpstg, Seastg, Stgfrc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine which stage of the current crop season that the current
   !     date falls, as well as what fraction of that stage has passed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncrp
   INTEGER, INTENT(IN) :: Icrop
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   INTEGER, INTENT(IN), DIMENSION(4, Ncrp) :: Crpdat
   REAL, INTENT(IN), DIMENSION(4, Ncrp) :: Crpstg
   INTEGER, INTENT(INOUT) :: Seastg
   REAL, INTENT(OUT) :: Stgfrc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NCRP   - number of crops per year
   !     ICROP  - index of current crop; or zero if none is current
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - unit number of message wdm file
   !     NDAY   - number of days in each month
   !     CRPDAT - month/day of planting and harvesting for each crop
   !     CRPSTG - fractions of season comprising each stage
   !     SEASTG - stage of current crop season
   !     STGFRC - fraction of current stage that has passed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, eknt, hday, hmon, mon, nowdif, pday, pmon, stg, totdif, yr
   INTEGER, DIMENSION(5) :: hdatim, pdatim
   REAL :: seafrc

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL diftim, endate, stdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize dummy error count
   eknt = 0

   pmon = Crpdat(1, Icrop)
   pday = Crpdat(2, Icrop)
   hmon = Crpdat(3, Icrop)
   hday = Crpdat(4, Icrop)

   yr = Datim(1)
   mon = Datim(2)
   day = Datim(3)

   IF ((pmon < hmon) .OR. ((pmon == hmon) .AND. (pday < hday))) THEN
      !       current season does not cross year boundary
      !       planting and harvest both this calendar year
      pdatim(1) = yr
      hdatim(1) = yr
      !       current season crosses year boundary
   ELSE IF ((mon > pmon) .OR. ((mon == pmon) .AND. (day >= pday))) THEN
      !         near end of year after plant date
      pdatim(1) = yr
      hdatim(1) = yr + 1
   ELSE
      !         near beginning of year before harvest date
      pdatim(1) = yr - 1
      hdatim(1) = yr
   END IF

   !     fill in rest of planting and harvest dates
   pdatim(2) = pmon
   pdatim(3) = pday
   pdatim(4) = 0
   pdatim(5) = 0
   hdatim(2) = hmon
   hdatim(3) = hday
   hdatim(4) = 0
   hdatim(5) = 0

   !     convert season start and end dates to internal format
   CALL stdate(Nday, Messu, Msgfl, eknt, pdatim)
   CALL endate(Nday, Messu, Msgfl, eknt, hdatim)

   !     determine time since start of season to now and to end
   CALL diftim(pdatim, Datim, Nday, nowdif)
   CALL diftim(pdatim, hdatim, Nday, totdif)

   !     now find fraction of season, stage, and fraction of stage
   seafrc = float(nowdif) / float(totdif)
   stg = 0
   Seastg = 0
   Loop_1_1: DO
      stg = stg + 1
      IF (seafrc <= Crpstg(stg, Icrop)) THEN
         !         this is current stage
         Seastg = stg
         Stgfrc = seafrc / Crpstg(stg, Icrop)
      ELSE
         !         not yet current stage
         seafrc = seafrc - Crpstg(stg, Icrop)
      END IF
      IF ((stg >= 4) .OR. (Seastg/=0)) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE stgsel
