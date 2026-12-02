! SUBROUTINE init was moved from '../HBINUX.F90'
   SUBROUTINE init(Afileunit, Afilename, Areturncode)

      !  + + + PURPOSE + + +
      !!    Open and read headers from HSPF binary file.
      !

      !  + + + DUMMY ARGUMENTS + + +
      !
      INTEGER, INTENT(IN) :: Afileunit
      CHARACTER(*), INTENT(IN) :: Afilename
      INTEGER, INTENT(OUT) :: Areturncode

      !  + + + ARGUMENT DEFINITIONS + + +
      !     aFileUnit  - fortran unit number
      !     aFileName  - binary file name
      !     aReturnCode- return code
      !

      !  + + + COMMON BLOCKS + + +

      !  + + + SAVES + + +

      !  + + + LOCAL VARIABLES + + +
      !
      INTEGER :: i, j, k, lbinaryfileindex, ldatalevel, ldateindex, ldpos, lheaderindex, lios, &
            & lnextrec, lpos, lrecordindex, lvariableindex, lvariablenamelength
      TYPE(binaryfile), POINTER :: lbinaryfile
      TYPE(header), POINTER :: lheader
      LOGICAL :: lheaderfound
      TYPE(header) :: lheadertmp
      CHARACTER(8), DIMENSION(256) :: lvariablename

      !  + + + FUNCTIONS + + +

      !  + + + INTRINSICS + + +

      !  + + + DATA INITIALIZATIONS + + +

      !  + + + EXTERNALS + + +

      !  + + + STATEMENT INCLUDES + + +

      !  + + + END SPECIFICATIONS + + +

      !
      OPEN(UNIT = Afileunit, FILE=Afilename, STATUS="OLD", ACCESS="STREAM", FORM="UNFORMATTED", &
            & ACTION="READ", ERR=100, IOSTAT=lios)
      !
      !     TODO: support multiple binary files
      lbinaryfileindex = 1
      !
      MBinaryfiles(lbinaryfileindex)%filename = Afilename
      MBinaryfiles(lbinaryfileindex)%fileunit = Afileunit
      MBinaryfiles(lbinaryfileindex)%recordcount = 0
      MBinaryfiles(lbinaryfileindex)%headercount = 0
      !
      READ(Afileunit, POS=1) MBinbuffc(1)
      IF (MBinbuffi(1)/=253) THEN
         !       bad header
         !       TODO: error handling code
         Areturncode = 2
      ELSE
         lpos = 2
         DO WHILE (nextrecord(lbinaryfileindex, lpos))
            !         this reads through all records in the file
         END DO
         lbinaryfile => MBinaryfiles(lbinaryfileindex)
         WRITE(*, *) "EOF ", lbinaryfile%recordcount, lbinaryfile%headercount
         IF (lbinaryfile%headercount > 0) THEN
            ALLOCATE(lbinaryfile%headers(lbinaryfile%headercount))
            lheaderindex = 0
            DO lrecordindex = 1, lbinaryfile%recordcount
               lpos = lbinaryfile%records(lrecordindex)%startpos
               READ(Afileunit, POS=lpos + 4) lheadertmp%operationname
               READ(Afileunit, POS=lpos + 12) MBinbuffc4(1)
               lheadertmp%operationnumber = MBinbuffi(1)
               READ(Afileunit, POS=lpos + 16) lheadertmp%sectionname
               WRITE(lheadertmp%id, "(A8,I4,A8)") lheadertmp%operationname, &
                     & lheadertmp%operationnumber, lheadertmp%sectionname
               MBinbuffi(1) = 0
               READ(Afileunit, POS=lpos) MBinbuffc(1)
               IF (MBinbuffi(1) == 0) THEN
                  lvariableindex = 0
                  lpos = lpos + 24
                  DO WHILE (lpos < lbinaryfile%records(lrecordindex)%endpos)
                     READ(Afileunit, POS=lpos) MBinbuffc4(1)
                     lvariablenamelength = MBinbuffi(1)
                     lpos = lpos + 4
                     MBinbuffc8(1) = ""
                     READ(Afileunit, POS=lpos)(MBinbuffc(i), i = 1, lvariablenamelength)
                     lvariableindex = lvariableindex + 1
                     lvariablename(lvariableindex) = MBinbuffc8(1)
                     lpos = lpos + lvariablenamelength
                  END DO
                  lheaderindex = lheaderindex + 1
                  lheadertmp%constituentcount = lvariableindex
                  lheadertmp%datarecordstart = 0
                  lheadertmp%datarecordend = 0
                  lheadertmp%datarecordcount = 0
                  lheadertmp%recordindex = lrecordindex
                  IF (lheaderindex > 1) DEALLOCATE(lheadertmp%constituents)
                  ALLOCATE(lheadertmp%constituents(lvariableindex))
                  DO i = 1, lvariableindex
                     lheadertmp%constituents(i) = lvariablename(i)
                  END DO
                  !              this should copy the header, not point to it
                  lbinaryfile%headers(lheaderindex) = lheadertmp
                  !               write(*,*) "Header ", lHeader%RecordIndex, lHeaderIndex,
                  !     $                    lVariableIndex, lHeader%OperationName,
                  !     $                    lHeader%OperationNumber, lHeader%SectionName
                  !               do I = 1, lVariableIndex
                  !                 Write(*,*) "  Variable ", I,
                  !     $                      mHeaders(lHeaderIndex)%Constituents(I)
                  !               end do
               ELSE IF (MBinbuffi(1) == 1) THEN
                  !              note: this is a data record, header is used for the id
                  lheaderfound = .FALSE.
                  Loop_2_1: DO i = 1, lheaderindex
                     IF (lheadertmp%id == lbinaryfile%headers(i)%id) THEN
                        lheaderfound = .TRUE.
                        lheader => lbinaryfile%headers(i)
                        READ(Afileunit, POS=lpos + 28) ldatalevel
                        IF (lheader%datarecordcount(ldatalevel) == 0) THEN
                           lheader%datarecordstart(ldatalevel) = lrecordindex
                           lheader%datarecordend(ldatalevel) = lrecordindex
                           lheader%datarecordcount(ldatalevel) = 1
                           lbinaryfile%records(lrecordindex)%prevrecord = lheader%recordindex
                           lbinaryfile%records(lrecordindex)%nextrecord = 0
                           READ(Afileunit, POS=lpos + 24) MBinbuffc4(1)
                           lheader%unitflag = MBinbuffi(1)
                           ldateindex = 0
                           DO ldateindex = 1, 5
                              ldpos = lpos + 28 + (ldateindex * 4)
                              READ(Afileunit, POS=ldpos) MBinbuffc4(1)
                              lheader%datestart(ldateindex) = MBinbuffi(1)
                           END DO
                           !                     write(*,*) "  DateEndI1 ", lHeader%DateStart
                           !                    adjust start date to beginning of interval
                           SELECT CASE (ldatalevel)
                           CASE (1)
                           CASE (2)
                              lheader%datestart(4) = lheader%datestart(4) - 1
                              GOTO 2
                           CASE (3)
                              lheader%datestart(3) = lheader%datestart(3) - 1
                              GOTO 2
                           CASE (4)
                              lheader%datestart(2) = lheader%datestart(2) - 1
                              GOTO 2
                           CASE (5)
                              lheader%datestart(1) = lheader%datestart(1) - 1
                              GOTO 2
                           END SELECT
                           lheader%datestart(5) = lheader%datestart(5) - 1
                           2 IF (lheader%datestart(5) < 0) THEN
                              lheader%datestart(5) = 60 + lheader%datestart(5)
                              lheader%datestart(4) = lheader%datestart(4) - 1
                           END IF
                           IF (lheader%datestart(4) < 0) THEN
                              lheader%datestart(4) = 24 + lheader%datestart(4)
                              lheader%datestart(3) = lheader%datestart(3) - 1
                           END IF
                           IF (lheader%datestart(3) <= 0) THEN
                              WRITE(*, *) "NEED DAYMON HERE"
                              lheader%datestart(3) = 31 + lheader%datestart(3)
                              lheader%datestart(2) = lheader%datestart(2) - 1
                           END IF
                           IF (lheader%datestart(2) <= 0) THEN
                              lheader%datestart(2) = 12 + lheader%datestart(2)
                              lheader%datestart(1) = lheader%datestart(1) - 1
                           END IF
                           !                     write(*,*) "  DateStart ", lHeader%DateStart
                        ELSE
                           READ(Afileunit, POS=lpos + 24) MBinbuffc4(1)
                           IF (lheader%unitflag/=MBinbuffi(1)) WRITE(*, *) &
                                 & "BigProblemWithUnitFlagAt ", lrecordindex, lheader%unitflag, &
                                 & MBinbuffi(1)
                           ldateindex = 0
                           DO ldateindex = 1, 5
                              ldpos = lpos + 28 + (ldateindex * 4)
                              READ(Afileunit, POS=ldpos) lheader%dateend(ldateindex)
                           END DO
                           !                     write(*,*) "  DateEnd ", lHeader%DateEnd
                           lbinaryfile%records(lrecordindex) &
                                 & %prevrecord = lheader%datarecordend(ldatalevel)
                           j = lheader%datarecordend(ldatalevel)
                           lbinaryfile%records(j)%nextrecord = lrecordindex
                           lbinaryfile%records(lrecordindex)%nextrecord = 0
                           lheader%datarecordend(ldatalevel) = lrecordindex
                           lheader%datarecordcount(ldatalevel) &
                                 & = lheader%datarecordcount(ldatalevel) + 1
                        END IF
                        !                       write(*,*) "Header", I, "Record", lRecordIndex
                        !                       do j = 1, 5
                        !                          if (mHeaders(I)%DataRecordCount(J).gt.0) then
                        !                            write(*,*) "  Level",J,
                        !         $                     mHeaders(I)%DataRecordCount(J),
                        !         $                     mHeaders(I)%DataRecordStart(J),
                        !         $                     mHeaders(I)%DataRecordEnd(J)
                        !                          end if
                        !                       end do
                        EXIT Loop_2_1
                     END IF
                  END DO Loop_2_1
                  IF (.NOT.lheaderfound) WRITE(*, *) "MissingHeaderForDataAt ", lrecordindex
               ELSE
                  WRITE(*, *) "BadRecordTypeAt ", lrecordindex
               END IF
            END DO
         END IF
         !
         DO i = 1, lbinaryfile%headercount
            lheader => lbinaryfile%headers(i)
            WRITE(99, *) "Header", i, lheader%operationname, lheader%operationnumber, &
                  & lheader%sectionname, lheader%constituentcount, lheader%unitflag
            DO j = 1, lheader%constituentcount
               WRITE(99, *) "  Cons", lheader%constituents(j)
            END DO
            DO j = 1, 5
               IF (lheader%datarecordcount(j) > 0) THEN
                  WRITE(99, *) "  Level", j, lheader%datarecordcount(j), &
                        & lheader%datarecordstart(j), lheader%datarecordend(j)
                  k = lheader%datarecordcount(j) / 500
                  IF (.NOT.allocated(lheader%datarecordstart500)) THEN
                     ALLOCATE(lheader%datarecordstart500(k, 5))
                  END IF
                  IF (i > 0) THEN
                     k = 0
                     lnextrec = lheader%datarecordstart(j)
                     DO WHILE (k < lheader%datarecordcount(j))
                        k = k + 1
                        IF (mod(k, 500) == 0) lheader%datarecordstart500(k / 500, j) = lnextrec
                        lnextrec = lbinaryfile%records(lnextrec)%nextrecord
                     END DO
                  END IF
               END IF
            END DO
         END DO
         Areturncode = 0
      END IF
      RETURN
      !       TODO: error handling code
      100 Areturncode = 1
      RETURN
      !
   END SUBROUTINE init

! SUBROUTINE checkmember was moved from '../HBINUX.F90'
   SUBROUTINE checkmember(Abinaryfileindex, Aheaderindex, Aconstituent, Aconstituentindex, &
         & Atimecodemin, Adatastart, Adataend, Aunits, Akind)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Abinaryfileindex
      INTEGER, INTENT(IN) :: Aheaderindex
      CHARACTER(6), INTENT(IN) :: Aconstituent
      INTEGER, INTENT(OUT) :: Aconstituentindex
      INTEGER, INTENT(OUT) :: Atimecodemin
      INTEGER, INTENT(OUT), DIMENSION(6) :: Adatastart
      INTEGER, INTENT(OUT), DIMENSION(6) :: Adataend
      INTEGER, INTENT(OUT) :: Aunits
      INTEGER, INTENT(OUT) :: Akind
      !
      ! Local variable declarations
      !
      INTEGER :: i
      TYPE(binaryfile), POINTER :: lbinaryfile
      CHARACTER(6) :: lconstituent
      TYPE(header), POINTER :: lheader
      !
      ! End of declarations
      !
      !
      !     + + + DUMMY ARGUMENTS + + +
      !
      !     + + + ARGUMENT DEFINITIONS + + +
      !     aConstituentIndex - constituent index, negative if problem
      !                     0 - no match
      !                    -1 - bad binary file index
      !                    -2 - bad header index
      !     aTimeCodeMin - minimum time code, 0 if no data
      !     aDataStart   - starting date of data
      !     aDataEnd     - ending date of data
      !
      !     + + + LOCAL VARIABLES + + +
      !
      !     + + + END SPECIFICATIONS + + +
      !
      Atimecodemin = 0
      IF (Abinaryfileindex == 1) THEN
         lbinaryfile => MBinaryfiles(Abinaryfileindex)
         IF (Aheaderindex >= 1 .AND. Aheaderindex <= lbinaryfile%headercount) THEN
            lheader => lbinaryfile%headers(Aheaderindex)
            Loop_1_1: DO i = 1, 5
               IF (lheader%datarecordcount(i) > 0) THEN
                  Atimecodemin = i
                  Adatastart = lheader%datestart
                  Adataend = lheader%dateend
                  Aunits = lheader%unitflag
                  !               TODO: define kind
                  Akind = 3
                  EXIT Loop_1_1
               END IF
            END DO Loop_1_1
            Aconstituentindex = 0
            Loop_1_2: DO i = 1, lheader%constituentcount
               lconstituent = lheader%constituents(i)(3:8)
               IF (Aconstituent == lconstituent) THEN
                  Aconstituentindex = i
                  EXIT Loop_1_2
               END IF
            END DO Loop_1_2
         ELSE
            Aconstituentindex = -2
         END IF
      ELSE
         Aconstituentindex = -1
      END IF
      !
   END SUBROUTINE checkmember

! SUBROUTINE getbdatatest was moved from '../HBINUX.F90'
   SUBROUTINE getbdatatest
      !
      ! Local variable declarations
      !
      INTEGER :: i, i1, lgetcount, lgetindex, lhbnindex, lnumvalues, lnumvaluestotal, lreturncode, &
            & lvaluesize
      INTEGER, DIMENSION(6) :: lstartdate
      REAL, DIMENSION(5000) :: lvalues
      REAL :: lvaluestotal, lvaluestotalnow
      EXTERNAL timadd
      !
      ! End of declarations
      !
      !
      !
      WRITE(*, *) "GetBDataTest"
      !
      i1 = 1
      lhbnindex = 1
      lvaluesize = ubound(lvalues, 1)

      DO i = 2, 5
         lvalues = 0.0
         lvaluestotal = 0.0
         lnumvaluestotal = MBinaryfiles(lhbnindex)%headers(1)%datarecordcount(i)
         lgetcount = 1 + lnumvaluestotal / lvaluesize
         DO lgetindex = 1, lgetcount
            IF (lgetindex < lgetcount) THEN
               lnumvalues = lvaluesize
            ELSE
               lnumvalues = lnumvaluestotal - ((lgetcount - 1) * lvaluesize)
            END IF
            IF (lgetindex == 1) THEN
               lstartdate = MBinaryfiles(lhbnindex)%headers(1)%datestart
            ELSE
               CALL timadd(lstartdate, i + 1, i1, lvaluesize, lstartdate)
            END IF
            CALL getbdata(lhbnindex, "EXTMOD  ", 66, "Met     ", i, "I:PREC1 ", lstartdate, &
                  & lnumvalues, lvalues, lreturncode)
            lvaluestotalnow = sum(lvalues(1:lnumvalues))
            lvaluestotal = lvaluestotal + lvaluestotalnow
            WRITE(*, *) lreturncode, i, lgetindex, lvaluestotalnow, lvaluestotal
         END DO
      END DO
      !
   END SUBROUTINE getbdatatest
