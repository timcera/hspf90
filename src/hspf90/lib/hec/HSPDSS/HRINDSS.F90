SUBROUTINE dssds(Msgfl, Messu, Volno, Gapst, Gapkw1, Syst, Syskw1, Amdkw1, Amdst, Sdatim, Edatim, &
      & Trflag, Outlev, Maxttb, Ecount, Num, Delt, Unt, Nts, Gapcd, Amdcd, Tabl, Tablr)
   USE hspf_pathname_state, ONLY: &
         npath, &
         dssdsn, &
         dssfl, &
         dtypi, &
         cpath, &
         ctype, &
         dtpkw1
   USE hspf_dss_file_state, ONLY: &
         dssopn, &
         ifltab
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   !*** End of declarations

   !  + + + PURPOSE + + +
   !     process a reference to a time series dataset in a dss file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Volno
   CHARACTER(LEN=4), INTENT(IN) :: Gapst
   CHARACTER(LEN=1), INTENT(IN) :: Gapkw1(8)
   CHARACTER(LEN=4), INTENT(IN) :: Syst
   CHARACTER(LEN=1), INTENT(IN) :: Syskw1(8)
   CHARACTER(LEN=1), INTENT(IN) :: Amdkw1(12)
   CHARACTER(LEN=4), INTENT(IN) :: Amdst
   INTEGER, INTENT(IN) :: Sdatim(5)
   INTEGER, INTENT(IN) :: Edatim(5)
   INTEGER, INTENT(IN) :: Trflag
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Maxttb
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Num
   INTEGER, INTENT(OUT) :: Delt
   INTEGER, INTENT(OUT) :: Unt
   INTEGER, INTENT(OUT) :: Nts
   INTEGER, INTENT(OUT) :: Gapcd
   INTEGER, INTENT(OUT) :: Amdcd
   INTEGER, INTENT(OUT) :: Tabl(10, Maxttb)
   REAL, INTENT(OUT) :: Tablr(10, Maxttb)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - fortran unit number of HSPF message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     VOLNO  - data record ID number in PATHNAMES block.
   !     GAPST  - gap value string
   !     GAPKW1 - gap value keyword library
   !     SYST   - unit system string
   !     SYSKW1 - unit system keyword library
   !     AMDKW1 - access mode keyword library
   !     AMDST  - amend code string
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     TRFLAG - target flag - 1 if target, 0 if source
   !     OUTLEV - run interpreter output level
   !     MAXTTB - maximum size of time series group table
   !     ECOUNT - count(s) of specific errors
   !     NUM    - data record ID number (negative)
   !     DELT   - data time step in minutes
   !     UNT    - unit system
   !     NTS    - number of components, always 1 for DSS
   !     GAPCD  - gap code for handling missing source data
   !     AMDCD  - amend code for writing target data
   !     TABL   - time series group table - integer version
   !     TABLR  - time series group table - real version

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp, i80, i, id, dssfil, i64, i8, bpart(6), epart(6), lpart(6), retcod, i3, &
         & ptypi, j, i2, i4, blanki, rets, rete, kind
   REAL :: rdum
   CHARACTER(LEN=1) :: blank1
   CHARACTER(LEN=4) :: stime, etime, obuff, blank4
   CHARACTER(LEN=8) :: ptype, dtype1, dtype2, cdum, chstr
   CHARACTER(LEN=20) :: sdate, edate
   CHARACTER(LEN=80) :: path

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (obuff, obuf1)
   CHARACTER(LEN=1) :: chstr1(8), obuf1(4)

   !  + + + FUNCTIONS + + +
   INTEGER :: strfnd, chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i2, i3, i4, i8, i64, i80/2, 3, 4, 8, 64, 80/
   DATA blank1/" "/
   DATA blank4/"    "/
   99004 FORMAT(a4)

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, zipc, copyc, zupath, zgintl, chkstr, tim2ch, zrrts, strfnd, addcdt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 219

   IF (Outlev > 6) THEN
      WRITE(Messu, 99002)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(1X, "BEGIN CHECKING/EXPANDING A DSS FILE REFERENCE")
   END IF

   CALL zipc(i80, blank1, path)
   READ(blank4, 99001) blanki

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a4)

   !     look up pathname
   id = 0
   i = 0
   Loop_1_1: DO
      i = i + 1
      IF (i > npath) THEN
         !         error - data record not found in PATHNAMES block
         id = -1
         !         check for pathname
      ELSE IF (Volno == dssdsn(i)) THEN
         !           found
         id = i
         dssfil = dssfl(id)
         ptypi = dtypi(id)
         CALL copyc(i64, cpath(id), path)
         CALL copyc(i8, ctype(id), ptype)
      END IF
      IF (id/=0) THEN

         IF (id <= 0) THEN
            !       error - data record not found in PATHNAMES block
            CALL omsti(Volno)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         ELSE IF (id > 0) THEN
            !       check to see if file is open
            IF (dssopn(dssfl(id)) <= 0) THEN
               !         error - file is not opened
               CALL omsti(Volno)
               CALL omsti(dssfl(id))
               sgrp = 12
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               id = -2
            END IF
         END IF

         IF (id > 0) THEN
            !       process member

            !       check delt
            CALL zupath(path, bpart, epart, lpart, retcod)
            i = 1
            CALL zgintl(Delt, path(bpart(5):epart(5)), j, i)

            !         not a regular time series - set dummy value for DELT
            IF (i/=0) Delt = 60

            IF (Trflag == 0) THEN
               !         check user-input for gapst; set gapcd
               IF (Gapst == blank4) THEN
                  !           default to gap value of undefined
                  Gapcd = 1
               ELSE
                  !           check user-supplied value
                  chstr(1:4) = Gapst
                  Gapcd = chkstr(i4, i2, chstr1, Gapkw1)
                  IF (Gapcd == 0) THEN
                     !             error - invalid gap value requested - undefined assumed
                     CALL omsti(Volno)
                     obuff = Gapst
                     CALL omstc(i4, obuf1)
                     sgrp = 2
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  ELSE
                     Gapcd = Gapcd - 1
                  END IF
               END IF
               !         target dataset - find access mode
            ELSE IF (Amdst == blank4) THEN
               !           default to REPL
               Amdcd = 1
            ELSE
               !           check user-supplied value
               chstr(1:4) = Amdst
               Amdcd = chkstr(i4, i3, chstr1, Amdkw1)
               IF ((Amdcd == 0) .OR. (Amdcd == 2)) THEN
                  !             error - invalid amend code
                  CALL omsti(Volno)
                  obuff = Amdst
                  CALL omstc(i4, obuf1)
                  sgrp = 3
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
            END IF

            !       convert run times from hspf internal format to dss
            CALL tim2ch(Sdatim, sdate, stime, retcod)
            !       move run start time forward 1 'data' interval
            i = 1
            CALL addcdt(Delt, i, sdate, stime)
            CALL tim2ch(Edatim, edate, etime, retcod)

            !       check data record by retrieving first and last data points
            i = 1
            CALL zrrts(ifltab(1, dssfil), path, sdate, stime, i, rdum, cdum, dtype1, j, rets)
            i = 1
            CALL zrrts(ifltab(1, dssfil), path, edate, etime, i, rdum, cdum, dtype2, j, rete)

            IF ((rets == 12) .OR. (rets == 24)) THEN
               !         error - pathname does not follow regular time-series
               !         conventions, including a correct "E" part
               CALL omsti(Volno)
               sgrp = 4
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            ELSE IF (rets == 20) THEN
               !         error - data is not regular time-series
               CALL omsti(Volno)
               sgrp = 5
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            ELSE IF ((rets > 10) .OR. (rete > 10)) THEN
               !         error - program bug - fatal problem reading data
               CALL omsti(Volno)
               CALL omsti(rets)
               CALL omsti(rete)
               sgrp = 6
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               !         no read error - check for data present
            ELSE IF (Trflag == 0) THEN
               !           source - all data must be present
               IF ((rets > 1) .OR. (rete > 1)) THEN
                  !             error - an endpoint is missing - assume data is absent
                  !             or incomplete
                  CALL omsti(Volno)
                  CALL omsti(rets)
                  CALL omsti(rete)
                  sgrp = 7
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
               !           target
            ELSE IF (Amdcd == 1) THEN
               !             adding data - data cannot already be present
               IF ((rets <= 4) .OR. (rete <= 4)) THEN
                  !               error - data already present
                  CALL omsti(Volno)
                  sgrp = 8
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
            END IF

            !       check user-supplied unit system
            IF (Syst == blank4) THEN
               !         blank - default to ENGL
               Unt = 1
            ELSE
               !         check for valid unit system
               chstr(1:4) = Syst
               Unt = chkstr(i4, i2, chstr1, Syskw1)
               IF (Unt == 0) THEN
                  !           error - invalid system string
                  CALL omsti(Volno)
                  obuff = Syst
                  CALL omstc(i4, obuf1)
                  sgrp = 9
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
            END IF

            !       check type of data record

            IF ((rets <= 1) .AND. (rete <= 1)) THEN
               !         data already exists

               !         check if type is consistent
               i = strfnd(i8, dtype1, i8, dtype2)
               IF (i/=1) THEN
                  !           error - type should not change over time
                  CALL omsti(Volno)
                  CALL omstc(i8, dtype1)
                  CALL omstc(i8, dtype2)
                  sgrp = 10
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               IF (ptypi/=0) THEN
                  !           user supplied type - check if matches data type
                  i = strfnd(i8, dtype1, i8, ptype)
                  IF (i/=1) THEN
                     !             error - type doesn't match
                     CALL omsti(Volno)
                     CALL omstc(i8, ptype)
                     CALL omstc(i8, dtype1)
                     sgrp = 11
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  END IF
               ELSE
                  !           no user supplied type - use data type if valid
                  chstr(1:8) = dtype1
                  ptypi = chkstr(i8, i4, chstr1, dtpkw1)
               END IF
            END IF

            !       find kind from type code
            IF (ptypi == 3) THEN
               !         inst-val is point
               kind = 1
            ELSE
               !         per-aver or per-cum is mean, or invalid/blank defaults
               kind = 2
            END IF

            !       output
            Num = -Volno
            Nts = 1
            DO i = 1, 2
               Tabl(i, Nts) = blanki
            END DO
            Tabl(3, Nts) = 0
            Tabl(4, Nts) = 0
            Tabl(5, Nts) = 0
            Tabl(6, Nts) = kind
            Tablr(8, Nts) = 0.0
            Tablr(9, Nts) = 1.0
         END IF

         IF (Outlev > 6) THEN
            WRITE(Messu, 99003)
            99003 FORMAT(1X, "END CHECKING/EXPANDING A DSS FILE REFERENCE")
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE dssds
