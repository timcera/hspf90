! SUBROUTINE wdtbdl was moved from '../WDTBLE.F90'
SUBROUTINE wdtbdl(Wdmsfl, Dsn, Tabnam, Tabind, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  delete WDM table from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(16), INTENT(IN) :: Tabnam
   INTEGER, INTENT(IN) :: Tabind
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Table data-set number
   !  TABNAM - Table data-set name
   !  TABIND - Table identifier
   !  RETCOD - Return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aspa, i, j, jp1, jp2, ldatvl, lind, lpos, lrec, nrow, pdat, pdatvl, pos1, pos2, &
         & rec1, rec2, recn, recx, rin1, rin2, tabcnt, tabdim, tgrppt, tind, totspa, tspa

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcdl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdmodt, wdptsp, wdrcup, wdtbfn, wtbdsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check data set existance, get record
   CALL wdtbfn(Wdmsfl, Dsn, Tabind, Tabnam, tabcnt, lrec, tgrppt, nrow, Retcod)

   IF (Retcod/=1) THEN
      !     problems, table not found, abort delete
      !     do delete
      lind = wdrcgo(Wdmsfl, lrec)
      i = 11
      pdat = WIbuff(i, lind)
      !     determine label position of table to delete
      lpos = pdat + 2 + 7 * (tgrppt - 1)
      !     determine start of data to delete
      pdatvl = WIbuff(lpos + 6, lind)
      !     get start of data to copy over
      CALL wdptsp(pdatvl, rec1, pos1)
      rin1 = wdrcgo(Wdmsfl, rec1)
      IF (tgrppt < tabcnt) THEN
         !        get start of data to move
         lpos = pdat + 2 + 7 * (tgrppt)
         ldatvl = WIbuff(lpos + 6, lind)
         CALL wdptsp(ldatvl, rec2, pos2)
         rin2 = wdrcgo(Wdmsfl, rec2)
         !        deleting table in middle of dsn
         DO i = tgrppt, tabcnt - 1
            !           be sure label in memory
            lind = wdrcgo(Wdmsfl, lrec)
            !           move label
            lpos = pdat + 2 + 7 * (i - 1)
            DO j = 1, 7
               jp1 = lpos + j - 1
               jp2 = jp1 + 7
               WIbuff(jp1, lind) = WIbuff(jp2, lind)
            END DO
            tabdim = WIbuff(lpos + 5, lind)
            !           get total space to move this table
            CALL wtbdsp(tabdim, tind, nrow, tspa, aspa)
            totspa = aspa + tspa * nrow + 2
            !           calc new start of the data for this table
            pdatvl = wdptcl(rec1, pos1)
            !           change pointer to data for table being moved
            WIbuff(lpos + 6, lind) = pdatvl
            !           update label rercord
            CALL wdrcup(Wdmsfl, lind)
            !           move data, copy next table onto space of deleted table
            DO j = 1, totspa
               WIbuff(pos1, rin1) = WIbuff(pos2, rin2)
               pos1 = pos1 + 1
               IF (pos1 > 512) THEN
                  !                 end of record, save record completed
                  CALL wdrcup(Wdmsfl, rin1)
                  !                 get next record
                  pos1 = 5
                  rec1 = WIbuff(4, rin1)
                  rin1 = wdrcgo(Wdmsfl, rec1)
               END IF
               pos2 = pos2 + 1
               IF (pos2 > 512) THEN
                  !                 end of record
                  pos2 = 5
                  rec2 = WIbuff(4, rin2)
                  rin2 = wdrcgo(Wdmsfl, rec2)
               END IF
            END DO
         END DO
      END IF
      !     clean out rest of current record
      DO i = pos1, 512
         WIbuff(i, rin1) = 0
      END DO
      CALL wdrcup(Wdmsfl, rin1)
      recn = WIbuff(4, rin1)
      IF (recn > 0) THEN
         Loop_1_1: DO
            !           delete any additional records
            !           get rec to delete
            rin1 = wdrcgo(Wdmsfl, recn)
            !           get next rec numb(if any)
            recx = WIbuff(4, rin1)
            !           delete the record
            i = wdrcdl(Wdmsfl, recn)
            recn = recx
            IF (recn == 0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF

      !     be sure label in memory
      lind = wdrcgo(Wdmsfl, lrec)
      !     delete label at TABCNT
      lpos = pdat + 2 + 7 * (tabcnt - 1)
      DO i = 1, 7
         WIbuff(lpos, lind) = 0
         lpos = lpos + 1
      END DO

      tabcnt = tabcnt - 1
      WIbuff(pdat, lind) = tabcnt
      pdatvl = wdptcl(rec1, pos1)
      WIbuff(pdat + 1, lind) = pdatvl
      !     update label rercord
      CALL wdrcup(Wdmsfl, lind)
      !     set dataset modification date attribute
      CALL wdmodt(Wdmsfl, Dsn)
   END IF

END SUBROUTINE wdtbdl
