!     utwdmd.f 2.1 9/4/91

FUNCTION wdrcgo(wdmsfl, rrec)
   USE hspf_shared_buffer_state, ONLY: &
         conrec, &
         recno, &
         wdmfun, &
         nxtpos, &
         prepos, &
         frepos, &
         wdmcnt, &
         wdmopn, &
         maxrec, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the index of the user requested record within
   !     the WDM in memory buffer of records.  The record is read
   !     from the WDM file and pointers are updated, as required.
   !     If the record is already in the buffer, the index is returned.
   !     If the record is not in the buffer, the oldest record in
   !     the buffer is replaced with the record read from the WDM file.
   !     For a negative RREC, the index of an empty record is returned.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: rrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  RREC   - record number to find and place in buffer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: badcnt

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cwdm, donfg, i, ind, nind, pind, rind, xind
   LOGICAL :: open
   CHARACTER(255) :: str, wdname

   !  + + + FUNCTIONS + + +
   INTEGER :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA badcnt/0/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     WRITE(STR,*) 'ADWDM:UTWDMD:WDRCGO',wdmsfl,rrec
   !     CALL LOG_MSG(STR)

   rind = 0
   cwdm = 0
   donfg = 0
   loop_1_2: DO

      cwdm = cwdm + 1
      !         we know about this wdm file
      IF (wdmopn(cwdm) == wdmsfl) donfg = 1
      IF (cwdm >= wdmcnt .OR. donfg/=0) THEN

         !     write(STR,*) 'ADWDM:UTWDMD:WDRCGO2',cwdm,donfg,wdmcnt
         !     CALL LOG_MSG(STR)
         !     write(STR,*) 'ADWDM:UTWDMD:WDRCGO3',maxrec(cwdm),wdmopn(cwdm)
         !     CALL LOG_MSG(STR)

         IF (donfg == 1) THEN
            !       working with a valid file
            IF (abs(rrec) <= maxrec(cwdm)) THEN
               !         record is within allowable range
               IF (rrec >= 0) THEN
                  !           looking for an existing record
                  ind = 0
                  loop_2_1: DO
                     !             look for desired record in currently avail records
                     ind = ind + 1
                     !               its already in memory
                     IF (recno(ind) == rrec .AND. wdmfun(ind) == wdmsfl) rind = ind
                     IF (ind >= conrec .OR. rind/=0) EXIT loop_2_1
                  END DO loop_2_1
               END IF

               IF (rind == 0) THEN
                  !           record not found, allocate space for it
                  rind = frepos
                  IF (rrec > 0) THEN
                     INQUIRE(UNIT = wdmsfl, name=wdname, opened=open)
                     IF (open) THEN
                        !               read existing record from file
                        READ(wdmsfl, rec=rrec)(wibuff(i, rind), i = 1, 512)
                     ELSE
                        WRITE(str, *) "UTWDMD:NotOpen:", wdmsfl, rrec, trim(wdname)
                        !               CALL LOG_MSG(STR)
                     END IF
                  ELSE
                     !             return an empty buffer
                     DO i = 1, 512
                        wibuff(i, rind) = 0
                     END DO
                  END IF

                  frepos = nxtpos(frepos)
                  recno(rind) = abs(rrec)
                  wdmfun(rind) = wdmsfl
                  !           record found, update pointers to use this buffer space last
               ELSE IF (rind == frepos .OR. prepos(frepos) == rind) THEN
                  !             pointers are ok
                  !               update frepos
                  IF (rind == frepos) frepos = nxtpos(rind)
               ELSE
                  !             forward pointer first
                  nind = prepos(frepos)
                  pind = prepos(rind)
                  xind = nxtpos(rind)
                  nxtpos(pind) = nxtpos(rind)
                  nxtpos(rind) = frepos
                  nxtpos(nind) = rind
                  !             now back pointers
                  prepos(frepos) = rind
                  prepos(xind) = prepos(rind)
                  prepos(rind) = nind
               END IF
            END IF
         END IF

         IF (rind < 1 .OR. rind > conrec) THEN
            !       we have got a bad problem
            badcnt = badcnt + 1
            IF (badcnt < 50) THEN
               !         restrict the number of times this message is written
               !         to avoid filling up the pipe
               WRITE(*, *) "ADDWM:UTWDMD:WDRCGO:", wdmcnt, cwdm, donfg, maxrec(cwdm), rrec
               WRITE(*, *) "               want:", wdmsfl, " open:", (wdmopn(i), i = 1, wdmcnt)
            ELSE IF (badcnt == 50) THEN
               WRITE(*, *) "ADDWM:UTWDMD:WDRCGO: write no more messages"
            END IF
            rind = 1
         END IF

         wdrcgo = rind
         EXIT loop_1_2
      END IF
   END DO loop_1_2

END FUNCTION wdrcgo


SUBROUTINE wdflck(wdmsfl, retcod)
   USE hspf_wdm_file_location_state, ONLY: &
         pmxrec
   USE hspf_shared_buffer_state, ONLY: &
         mxwdm, &
         wdmcnt, &
         wdmopn, &
         maxrec, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check directory of WDM for major errors.  Checks version number
   !  and updates old version of WDM file to current version, when required.
   !  Determines the number of records in the WDM file and adds that
   !  value to the common block CFBUFF.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  RETCOD - return code
   !       0 - everything ok
   !     -89 - WDM file is invalid
   !     -88 - no room for another WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retcod = 0
   i = 0

   IF (wdmcnt > 0) THEN
      loop_1_1: DO
         !        see if file already open
         i = i + 1
         !           already open
         IF (wdmopn(i) == wdmsfl) i = wdmcnt + 1
         IF (i >= wdmcnt) EXIT loop_1_1
      END DO loop_1_1
   END IF

   IF (i == wdmcnt) THEN
      !     is there room for another WDM file?
      IF (wdmcnt < mxwdm) THEN
         !        another file allowed, save info about wdm file
         wdmcnt = wdmcnt + 1
         wdmopn(wdmcnt) = wdmsfl
         maxrec(wdmcnt) = 1
         !        check new wdm file
         rrec = 1
         rind = wdrcgo(wdmsfl, rrec)

         !        check first position pointer
         IF (wibuff(1, rind) == -998) THEN
            !           first position is ok, save max number of records
            maxrec(wdmcnt) = wibuff(pmxrec, rind)
         ELSE IF (wibuff(1, rind) == -999) THEN
            !           old version, update first record
            DO i = 439, 40, -1
               j = i + 73
               wibuff(j, rind) = wibuff(i, rind)
            END DO
            DO i = 40, 112
               wibuff(i, rind) = 0
            END DO
            !           indicate now new version
            wibuff(1, rind) = -998
            CALL wdrcup(wdmsfl, rind)
            maxrec(wdmcnt) = wibuff(pmxrec, rind)
         ELSE
            !           first position incorrect, return error
            retcod = -89
            wdmopn(wdmcnt) = 0
            maxrec(wdmcnt) = 0
            wdmcnt = wdmcnt - 1
         END IF
      ELSE
         !        cant have another wdm file open
         retcod = -88
      END IF
   END IF
END SUBROUTINE wdflck


SUBROUTINE wdflcl(wdmsfl, retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wdmcnt, &
         wdmopn, &
         maxrec
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Remove a WDM file from the open WDM buffer and adjust
   !  buffer accordingly.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  RETCOD - return code
   !       0 - everything ok
   !     -87 - can't remove message WDM file from buffer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdflnu

   !  + + + STATEMENT INCLUDES + + +

   !  + + + HISTORY + + +
   !  2005/06/30 JLK allow message file to be closed

   !  + + + END SPECIFICATIONS + + +

   retcod = 0

   !  WRITE(99,*,ERR=10) 'WDFLCL:entry',WDMSFL,
   !  #            ' count',WDMCNT,
   !  #            ' open:',(WDMOPN(I),I=1,WDMCNT)
   !10   CONTINUE

   !  loop to thru open files
   i = 1
   DO WHILE (i <= wdmcnt)
      IF (wdmopn(i)/=wdmsfl) THEN
         !        try next one
         i = i + 1
      ELSE
         !        this file is open

         !        check pointers in wdm file
         !        TODO: how slow is this?
         !        CALL WDMCHK(WDMSFL,RETCOD)

         !        close the file
         CLOSE(UNIT = wdmsfl)

         !        mark records in buffer as not usable
         CALL wdflnu(wdmsfl)

         IF (i < wdmcnt) THEN
            !           move later wdm unit numbers
            DO j = i + 1, wdmcnt
               wdmopn(j - 1) = wdmopn(j)
               maxrec(j - 1) = maxrec(j)
            END DO
            !           reset the count
         ELSE
            !           just reset last values
            wdmopn(i) = 0
            maxrec(i) = 0
         END IF
         wdmcnt = wdmcnt - 1
         !        force exit from loop
         i = wdmcnt + 1
      END IF
   END DO

   !  WRITE(99,*,ERR=40) 'WDFLCL:exit:',WDMSFL,
   !  #            ' count',WDMCNT,
   !  #            ' open:',(WDMOPN(I),I=1,WDMCNT)
   !40   CONTINUE

END SUBROUTINE wdflcl


SUBROUTINE wdflnu(wdmsfl)
   USE hspf_shared_buffer_state, ONLY: &
         conrec, &
         recno, &
         wdmfun
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  mark records in buffer as not usable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  mark records in buffer as not usable
   DO i = 1, conrec
      IF (wdmfun(i) == wdmsfl) THEN
         !        unusable
         wdmfun(i) = 0
         recno(i) = 0
      END IF
   END DO

END SUBROUTINE wdflnu


SUBROUTINE wdrcup(wdmsfl, rind)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Write record index number RIND from the buffer of records
   !  to the WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: rind

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  RIND   - buffer index number of record to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, rrec
   INTEGER(KIND=INT32) :: ios

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rrec = recno(rind)
   WRITE(wdmsfl, rec=rrec, err=100, iostat=ios)(wibuff(i, rind), i = 1, 512)
   RETURN
   !  big problem writing to wdm file
   100 WRITE(*, *) "WDRCUP, ERROR ON WRITE, RREC, IOS:", rrec, ios
   !  STOP

END SUBROUTINE wdrcup


FUNCTION wdrcgn(wdmsfl, prprrc, scprrc)
   USE hspf_wdm_file_location_state, ONLY: &
         pfrrec
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the next free record from the WDM file and add it to
   !  the WDM buffer of records.  Update pointers on WDM file for
   !  primary and secondary records and initialize new record pointers.
   !  Returns index number in WDM buffer of records.  Returns 0 if no
   !  record available.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER, INTENT(IN) :: prprrc
   INTEGER, INTENT(IN) :: scprrc

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  PRPRRC - primary record pointer
   !  SCPRRC - secondary record pointer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fnrec, newrec, pnrec, pprec, rind, rrec, snrec, sprec

   !  + + + FUNCTIONS + + +
   INTEGER :: wdrcgn
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   wdrcgn = 0
   !  get directory record
   rrec = 1
   rind = wdrcgo(wdmsfl, rrec)
   !  get next free record number
   newrec = wibuff(pfrrec, rind)
   IF (newrec/=0) THEN
      !     record is available, use it
      IF (prprrc/=0 .OR. scprrc/=0) THEN
         !        update previous records
         pprec = abs(prprrc)
         sprec = scprrc
         IF (prprrc > 0) THEN
            !           get primary previous record
            rind = wdrcgo(wdmsfl, pprec)
            !           save old next record pointer
            pnrec = wibuff(2, rind)
            !           update next record pointer
            wibuff(2, rind) = newrec
            !             write record
            IF (pprec/=scprrc) CALL wdrcup(wdmsfl, rind)
         ELSE
            !           no primary previous record
            pnrec = 0
         END IF

         IF (sprec/=0) THEN
            !           get secondary previous record
            rind = wdrcgo(wdmsfl, sprec)
            !           save old next record pointer
            snrec = wibuff(4, rind)
            !           update next record pointer
            wibuff(4, rind) = newrec
            !           write record
            CALL wdrcup(wdmsfl, rind)
         ELSE
            snrec = 0
         END IF

         !        update next records
         IF (pnrec/=0) THEN
            !           get primary previous next record
            rind = wdrcgo(wdmsfl, pnrec)
            !           update previous rec pointer
            wibuff(1, rind) = newrec
            !             write record
            IF (pnrec/=snrec) CALL wdrcup(wdmsfl, rind)
         END IF
         IF (snrec > 0) THEN
            !           get secondary next record
            rind = wdrcgo(wdmsfl, snrec)
            !           update previous record pointer
            wibuff(3, rind) = newrec
            !           write record
            CALL wdrcup(wdmsfl, rind)
         END IF
      ELSE
         !        no pointers in use (directory record)
         pprec = 0
         pnrec = 0
         sprec = 0
         snrec = 0
      END IF

      !     initialize nex record
      !     get next record pointer
      rind = wdrcgo(wdmsfl, newrec)
      fnrec = wibuff(2, rind)
      !     fix pointers on new record
      wibuff(1, rind) = pprec
      wibuff(2, rind) = pnrec
      wibuff(3, rind) = sprec
      wibuff(4, rind) = snrec
      !     write new record
      CALL wdrcup(wdmsfl, rind)
      !     update directory
      rrec = 1
      rind = wdrcgo(wdmsfl, rrec)
      wibuff(pfrrec, rind) = fnrec
      CALL wdrcup(wdmsfl, rind)
      !     return index of new record
      wdrcgn = wdrcgo(wdmsfl, newrec)
   END IF

END FUNCTION wdrcgn


FUNCTION wdrcgx(wdmsfl, prprrc, scprrc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the next free record from the WDM file. If no free records
   !  are available, add twenty records to the WDM file.  Add free
   !  record to the WDM buffer of records.  Update pointers on WDM file
   !  for primary and secondary records and initialize new record pointers.
   !  Returns index number in WDM buffer of records.  Returns 0 if no
   !  record available.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: prprrc
   INTEGER :: scprrc

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  PRPRRC - primary record pointer
   !  SCPRRC - secondary record pointer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: frerec, numadd, rind

   !  + + + FUNCTIONS + + +
   INTEGER :: wdrcgx
   INTEGER, EXTERNAL :: wdrcgn

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcad

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  try to get new record
   rind = wdrcgn(wdmsfl, prprrc, scprrc)
   IF (rind == 0) THEN
      !     no new records available, add some
      numadd = 20
      CALL wdrcad(wdmsfl, numadd, frerec)
      rind = wdrcgn(wdmsfl, prprrc, scprrc)
   END IF

   wdrcgx = rind

END FUNCTION wdrcgx


SUBROUTINE wdrcad(wdmsfl, numadd, frerec)
   USE hspf_wdm_file_location_state, ONLY: &
         pmxrec, &
         pfrrec
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wdmcnt, &
         wdmopn, &
         maxrec, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Add NUMADD records to the WDM file.  Update directory
   !  record on the WDM file (record 1).  Returns record number
   !  of the first free record in the WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: numadd
   INTEGER, INTENT(INOUT) :: frerec

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  NUMADD - number of records to add
   !  FREREC - record number of first free record in the WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lmxrec, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get directory
   rrec = 1
   rind = wdrcgo(wdmsfl, rrec)

   lmxrec = wibuff(pmxrec, rind)
   frerec = wibuff(pfrrec, rind)

   IF (frerec == 0) THEN
      !     no current free records, ok to add more
      !     update free record value
      frerec = lmxrec + 1
      rrec = lmxrec
      lmxrec = lmxrec + numadd
      !     update in memory buffer
      i = 0
      loop_1_1: DO
         i = i + 1
         IF (wdmopn(i) == wdmsfl) THEN
            !           this is it
            maxrec(i) = lmxrec
            i = wdmcnt
         END IF
         IF (i >= wdmcnt) THEN
            DO
               !              loop to add new records
               rrec = rrec + 1
               rind = wdrcgo(wdmsfl, -rrec)
               !              fix primary forward pointer
               IF (rrec < lmxrec) wibuff(2, rind) = rrec + 1
               !              write record
               CALL wdrcup(wdmsfl, rind)
               rrec = recno(rind)
               IF (rrec >= lmxrec .OR. rrec <= 0) THEN

                  !                 update directory
                  rrec = 1
                  rind = wdrcgo(wdmsfl, rrec)
                  wibuff(pmxrec, rind) = lmxrec
                  wibuff(pfrrec, rind) = frerec
                  CALL wdrcup(wdmsfl, rind)
                  EXIT loop_1_1
               END IF
            END DO
         END IF
      END DO loop_1_1
   END IF

END SUBROUTINE wdrcad


FUNCTION wddrrc(wdmsfl, dsn, opt)
   USE hspf_wdm_file_location_state, ONLY: &
         pdirpt
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Determine WDM file directory record number for data-set
   !  number DSN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: opt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data-set number
   !  OPT    - option flag
   !     1 - add a directory record
   !     2 - delete a directory record
   !     other (0) - neither

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dind, dpt, drec, prec, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER :: wddrrc
   INTEGER, EXTERNAL :: wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  write(*,*) 'ADWDM:UTWDMD:WDDRRC',wdmsfl,dsn,opt
   rrec = 1
   rind = wdrcgo(wdmsfl, rrec)
   dpt = pdirpt + ((dsn - 1) / 500)
   IF (dpt > 512) dpt = 512
   IF (opt == 2) THEN
      !     delete reference to record
      wibuff(dpt, rind) = 0
      !     update file def record
      CALL wdrcup(wdmsfl, rind)
      !     need a dummy value to return
      drec = 0
   ELSE
      drec = wibuff(dpt, rind)
      IF (drec == 0 .AND. opt == 1) THEN
         !        add new directory record
         prec = 0
         dind = wdrcgx(wdmsfl, prec, prec)
         drec = recno(dind)
         rind = wdrcgo(wdmsfl, rrec)
         wibuff(dpt, rind) = drec
         CALL wdrcup(wdmsfl, rind)
      END IF
   END IF

   wddrrc = drec

END FUNCTION wddrrc


SUBROUTINE wdschk(wdmsfl, dsn, dstyp, lrec, grcnt, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check WDM data set existance and type.  Return first
   !  record number and number of groups in data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: dstyp
   INTEGER, INTENT(OUT) :: lrec
   INTEGER, INTENT(OUT) :: grcnt
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data-set number
   !  DSTYP  - data-set type
   !     1 - time series
   !     2 - table
   !     3 - schematic
   !     4 - project
   !     5 - vector
   !     6 - rastor
   !     7 - space-time
   !     8 - attribute
   !     9 - message
   !  LREC   - record number of first record in data set (contains label)
   !  GRCNT  - number of groups in data set
   !  RETCOD - return code
   !       0 - data set exists and is correct DSTYP
   !     -81 - data set does not exist
   !     -82 - data set exists, but is wrong DSTYP
   !     -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: gpflg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdscha

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  default is to assume read only
   gpflg = 1

   CALL wdscha(wdmsfl, dsn, dstyp, gpflg, lrec, grcnt, retcod)

END SUBROUTINE wdschk


SUBROUTINE wdscha(wdmsfl, dsn, dstyp, gpflg, lrec, grcnt, retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check WDM data set existence, type and ability to update.
   !  Return first record number and number of groups in data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: dstyp
   INTEGER, INTENT(IN) :: gpflg
   INTEGER, INTENT(OUT) :: lrec
   INTEGER, INTENT(OUT) :: grcnt
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data-set number
   !  DSTYP  - data-set type
   !     1 - time series
   !     2 - table
   !     3 - schematic
   !     4 - project
   !     5 - vector
   !     6 - rastor
   !     7 - space-time
   !     8 - attribute
   !     9 - message
   !  GPFLG  - read(1)/write(2) flag
   !  LREC   - record number of first record in data set (contains label)
   !  GRCNT  - number of groups in data set
   !  RETCOD - return code
   !       0 - data set exists and is correct DSTYP
   !     -81 - data set does not exist
   !     -82 - data set exists, but is wrong DSTYP
   !     -84 - data set number out of range
   !     -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lind, pdat, pos, saind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo, wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retcod = 0
   !  write(*,*) 'ADWDM:UTWDMD:WDSCHA',wdmsfl,dsn,dstyp,gpflg
   !  does dataset exist
   CALL wddsck(wdmsfl, dsn, lrec, retcod)
   !  write(*,*) 'ADWDM:UTWDMD:WDSCHA',lrec,retcod
   IF (retcod == 0) THEN
      !     data set exists, get label
      lind = wdrcgo(wdmsfl, lrec)
      !     check data-set type
      IF (dstyp/=wibuff(6, lind)) THEN
         !        not expected type of data-set
         retcod = -82
      ELSE
         !        calculate number of groups in data set
         pdat = wibuff(11, lind)
         grcnt = wibuff(pdat, lind)
      END IF
   END IF
   IF (retcod == 0 .AND. gpflg == 2) THEN
      !     check read/write flag
      saind = 35
      pos = wdsasv(saind, wibuff(1, lind))
      IF (pos > 0) THEN
         !        read/write flag available
         !           trying to write to a read only data set
         IF (wibuff(pos, lind) == 1) retcod = -85
      END IF
   END IF

END SUBROUTINE wdscha


FUNCTION wdckdt(wdmsfl, dsn)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check data set for existance and type, returns:
   !  0 - data set does not exist
   !  or data-set type
   !  1 - time series      6 - rastor
   !  2 - table            7 - space-time
   !  3 - schematic        8 - attribute
   !  4 - project          9 - message
   !  5 - vector

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data-set number to be checked

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dsnfrc, dstype, retcod, rind

   !  + + + FUNCTIONS + + +
   INTEGER :: wdckdt
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wddsck(wdmsfl, dsn, dsnfrc, retcod)
   IF (dsnfrc > 0) THEN
      !     data set exists
      rind = wdrcgo(wdmsfl, dsnfrc)
      dstype = wibuff(6, rind)
   ELSE
      !     data set does not exist
      dstype = 0
   END IF

   wdckdt = dstype

END FUNCTION wdckdt


SUBROUTINE wddsck(wdmsfl, dsn, drec, retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check data set for existence and return record number of
   !  first record in data set (contains label)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data-set number to be checked
   !  DREC   - record number of first record in data set
   !  RETCOD - return code
   !       0 - data set exists
   !     -81 - data set does not exist
   !     -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !  LOGICAL   OPN

   INTEGER :: dirrec, i, opt, rind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wddrrc, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  INQUIRE(UNIT=99,OPENED=OPN)
   !  IF (OPN) WRITE(99,*) 'ADWDM:UTWDMD:WDDSCK',wdmsfl,dsn

   retcod = 0
   !       dataset number out of range
   IF (dsn < 1 .OR. dsn > 32000) retcod = -84
   IF (retcod == 0) THEN
      !     get directory record number
      opt = 0
      dirrec = wddrrc(wdmsfl, dsn, opt)

      !     IF (OPN) WRITE(99,*) 'ADWDM:UTWDMD:WDDSCK:dirrec',dirrec

      IF (dirrec > 0) THEN
         !        directory exists, get it
         rind = wdrcgo(wdmsfl, dirrec)
         !        calculate offset within record for our dsn
         i = mod(dsn, 500) + 4
         IF (i == 4) i = 504
         !        get record dsn begins on
         drec = wibuff(i, rind)
      ELSE
         !        no directory, dsn cant exist
         drec = 0
      END IF
      !     IF (OPN) THEN
      !     WRITE(99,*) 'ADWDM:UTWDMD:WDDSCK:',WDMSFL,DSN,DIRREC,DREC
      !     END IF

      !         data set does not exist
      IF (drec == 0) retcod = -81
   END IF

END SUBROUTINE wddsck


SUBROUTINE wdbfin
   USE hspf_wdm_file_location_state, ONLY: pfname, &
         pmxrec, &
         pfrrec, &
         ptsnum, &
         pdirpt
   USE hspf_shared_buffer_state, ONLY: &
         conrec, &
         mxwdm, &
         recno, &
         wdmfun, &
         nxtpos, &
         prepos, &
         frepos, &
         wdmcnt, &
         wdmopn, &
         maxrec
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize pointers and counters for WDM buffer of records.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  initialize  common CFBUFF variables as required
   DO i = 1, conrec
      nxtpos(i) = i + 1
      prepos(i) = i - 1
      recno(i) = 0
      wdmfun(i) = 0
   END DO

   nxtpos(conrec) = 1
   prepos(1) = conrec
   frepos = 1
   wdmcnt = 0
   DO i = 1, mxwdm
      wdmopn(i) = 0
      maxrec(i) = 0
   END DO

   !  initialize  CDRLOC
   pfname = 9
   pmxrec = 29
   pfrrec = 31
   ptsnum = 32
   pdirpt = 113

END SUBROUTINE wdbfin


SUBROUTINE wdcrea(wdmsfl)
   USE hspf_wdm_file_location_state, ONLY: &
         pmxrec
   USE hspf_shared_buffer_state, ONLY: &
         wdmcnt, &
         wdmopn, &
         maxrec, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Adds directory record and 19 empty records to a new WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: frerec, i, lmxrec, numadd, retcod, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcad, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retcod = 0
   i = 0
   loop_1_1: DO
      i = i + 1
      IF (wdmopn(i) == wdmsfl) THEN
         !        its already open, can't create it
         retcod = -83
         i = wdmcnt
      END IF
      IF (i >= wdmcnt) THEN

         IF (retcod == 0) THEN
            !           ok to create a new file
            wdmcnt = wdmcnt + 1
            wdmopn(wdmcnt) = wdmsfl
            maxrec(wdmcnt) = 1

            rrec = -1
            rind = wdrcgo(wdmsfl, rrec)

            !           fill in values, previous record pointer
            wibuff(1, rind) = -998
            !           last record
            lmxrec = 1
            wibuff(pmxrec, rind) = lmxrec
            !           write the first record
            CALL wdrcup(wdmsfl, rind)
            !           now fill in the other records with all zero except for pointers
            numadd = 19
            CALL wdrcad(wdmsfl, numadd, frerec)
         END IF
         EXIT loop_1_1
      END IF
   END DO loop_1_1

END SUBROUTINE wdcrea


FUNCTION wdsasv(saind, tibuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines where values for particular search attribute
   !  start within data-set label, returns 0 if attribute is
   !  not present

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: saind
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(512) :: tibuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SAIND  - index of particular search attribute
   !  TIBUFF - buffer of search attributes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, pos, psa, samax

   !  + + + FUNCTIONS + + +
   INTEGER :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   psa = tibuff(10)
   samax = tibuff(psa)
   pos = 0
   i = 0
   loop_1_1: DO
      !     loop to look for desired attribute index number in label
      i = i + 1
      j = psa + i * 2
      !         attribute is present
      IF (tibuff(j) == saind) pos = tibuff(j + 1)
      IF (i >= samax .OR. pos/=0) THEN

         wdsasv = pos
         EXIT loop_1_1
      END IF
   END DO loop_1_1

END FUNCTION wdsasv


FUNCTION wdgivl(wdmsfl, rec, pos)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Returns the integer value stored in the WDM
   !  file at the specified position.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: rec
   INTEGER, INTENT(IN) :: pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  REC    - record number
   !  POS    - position within record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ind, ival

   !  + + + FUNCTIONS + + +
   INTEGER :: wdgivl
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ind = wdrcgo(wdmsfl, rec)
   IF (ind > 0) THEN
      !     valid record
      ival = wibuff(pos, ind)
   ELSE
      !     problem record
      ival = -999
   END IF

   wdgivl = ival

END FUNCTION wdgivl


FUNCTION wdgrvl(wdmsfl, rec, pos)
   USE hspf_shared_buffer_state, ONLY: &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Returns the real value stored in the WDM
   !  file at the specified position.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: rec
   INTEGER, INTENT(IN) :: pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  REC    - record number
   !  POS    - position within record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ind
   REAL :: rval

   !  + + + FUNCTIONS + + +
   REAL :: wdgrvl
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ind = wdrcgo(wdmsfl, rec)
   IF (ind > 0) THEN
      !     valid record
      rval = wrbuff(pos, ind)
   ELSE
      !     problem record
      rval = -999.0
   END IF

   wdgrvl = rval

END FUNCTION wdgrvl


FUNCTION wdgcvl(wdmsfl, rec, pos)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Returns the character value stored in the WDM
   !  file at the specified position.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: rec
   INTEGER, INTENT(IN) :: pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  REC    - record number
   !  POS    - position within record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: cval
   INTEGER :: ind, ival

   !  + + + FUNCTIONS + + +
   CHARACTER(4) :: wdgcvl
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ind = wdrcgo(wdmsfl, rec)
   IF (ind > 0) THEN
      !     valid record
      ival = wibuff(pos, ind)
      WRITE(cval, 99001) ival

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(a4)
   ELSE
      !     problem record
      cval = " "
   END IF

   wdgcvl = cval

END FUNCTION wdgcvl


SUBROUTINE wdgdrt(lptsnm)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  returns pointer to position where count of timeseries datasets
   !  is stored in WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: lptsnm

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LPTSNM - value of pointer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lptsnm = ptsnum

END SUBROUTINE wdgdrt


SUBROUTINE wddsnx(wdmsfl, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calls WDDSNP to search for the next data set greater than
   !  or equal to DSN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(INOUT) :: dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - input:  first data set to be checked
   !     valid range is 1 to 32000, inclusive
   !     output: -1 if the input DSN is outside the valid range
   !     or, the input DSN if it exists
   !     or, the next existing data set after DSN
   !     or, -1 if no data sets >= the input DSN exist

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: incr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsnp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   incr = 1
   CALL wddsnp(wdmsfl, incr, dsn)

END SUBROUTINE wddsnx


SUBROUTINE awvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Dummy routine to include unix what version information for the
   !  adwdm library.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE awvrsn


SUBROUTINE wddsnp(wdmsfl, incr, dsn)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Checks the wdm file directory records for existing data sets.
   !  Beginning with data set DSN, and incrementing or decrementing by
   !  INCR, the directory records are checked for an existing data set.
   !  The first existing data set is returned in DSN.  If no data set
   !  greater than or equal to (or less than or equal to) the input DSN
   !  is found, a value of -1 is returned for DSN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: incr
   INTEGER, INTENT(INOUT) :: dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  INCR   - value by which DSN is incremented/decremented in looking
   !           for next/previous data set
   !  DSN    - input:  first data set to be checked
   !     valid range is 1 to 32000, inclusive
   !     output: -1 if the input DSN is outside the valid range
   !     or, the input DSN if it exists
   !     or, the next existing data set after/before DSN
   !     or, -1 if no data sets >= (or <=) the input DSN exist

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: diff, dind, dirdsn, dirrec, doff, donfg, numinc, opt, rindx, rindx2

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wddrrc, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   donfg = 0
   100 IF (dsn < 1 .OR. dsn > 32000) THEN
      !     not in range
      donfg = 1
      dsn = -1
   ELSE
      !     might be ok, get directory record
      opt = 0
      dirrec = wddrrc(wdmsfl, dsn, opt)
      IF (dirrec > 0) THEN
         !        directory exists
         dind = wdrcgo(wdmsfl, dirrec)
         rindx = (dsn - 1) / 500 + 1
         loop_1_1: DO
            !           calculate offset within record for dsn
            doff = mod(dsn, 500) + 4
            !               last position on the directory record
            IF (doff == 4) doff = 504
            IF (wibuff(doff, dind) > 0) THEN
               !              it's a dataset
               donfg = 1
            ELSE
               !              no data set here, try another
               dsn = dsn + incr
               IF (dsn > 0 .AND. dsn < 32001) THEN
                  rindx2 = (dsn - 1) / 500 + 1
               ELSE
                  rindx2 = 0
               END IF
            END IF
            !           look more on this directory record?
            IF (donfg/=0 .OR. rindx/=rindx2) EXIT loop_1_1
         END DO loop_1_1
      ELSE
         !        no directory
         IF (incr > 0) THEN
            !           skip to next possible directory
            dirdsn = (((dsn - 1) / 500) + 1) * 500 + 1
         ELSE IF (incr < 0) THEN
            !           skip to previous directory, if any
            dirdsn = ((dsn - 1) / 500) * 500
         END IF
         !        find next dsn w/in that directory based on INCR
         diff = dirdsn - dsn
         numinc = diff / incr
         IF (mod(diff, incr)/=0) numinc = numinc + 1
         dsn = dsn + incr * numinc
      END IF
   END IF
   IF (donfg == 0) GOTO 100

END SUBROUTINE wddsnp
