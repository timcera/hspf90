SUBROUTINE binit(Binfrm)
   USE hspf_binary_buffer_state, ONLY: &
         fdflag, &
         maxhbn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !!    Set up any necessary binary file initialization, and determine
   !!    necessary file format type.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(30), INTENT(OUT) :: Binfrm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BINFRM - format for binary file - may be "FORMATTED" or "UNFORMATTED"

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + INCLUDES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Binfrm = "FORMATTED"

   DO i = 1, MAXHBN
      FDflag(i) = 0
   END DO

END SUBROUTINE binit


SUBROUTINE binhed(Binu, Optyp, Opno, Sect, Vcount, Clen, Chead)
   USE hspf_binary_buffer_state, ONLY: &
         fdflag, &
         binbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !!    Write a binary output header record for a section of an operation.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Binu
   CHARACTER(8), INTENT(INOUT) :: Optyp
   INTEGER, INTENT(IN) :: Opno
   CHARACTER(8), INTENT(INOUT) :: Sect
   INTEGER, INTENT(IN) :: Vcount
   INTEGER, INTENT(IN), DIMENSION(Vcount) :: Clen
   CHARACTER(*), INTENT(IN), DIMENSION(Vcount) :: Chead

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BINU   - fortran unit number of binary outout file
   !     OPTYP  - operation type
   !     OPNO   - operation ID number (LSID,RCHNO...)
   !     SECT   - model section (e.g. PWATER, HYDR..)
   !     VCOUNT - number of variables output
   !     CLEN   - array of variable name lengths
   !     CHEAD  - array of variable names

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cpos, i, i8, reclen
   CHARACTER(32) :: recfmt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cvarar, paklen

   !     + + + INCLUDES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i8 = 8

   !     first check if first record in file
   IF (FDflag(Binu) == 0) THEN
      !       this is first header record - initialize file with hex FD (253)
      BInbuf(1) = transfer(253, BInbuf(1))
      WRITE(Binu, "(A1)", ADVANCE="no") BInbuf(1)
      FDflag(Binu) = 1
   END IF

   !     create a record in the buffer

   !     record leader material

   !     leave room for record length to be filled in later
   !     record type for header is zero
   BInbuf(5:8) = transfer(0, BInbuf(5:8), 4)
   !     operation type
   CALL cvarar(i8, Optyp, i8, BInbuf(9))
   !     operation id number
   BInbuf(17:20) = transfer(Opno, BInbuf(17:20), 4)
   !     module section name
   CALL cvarar(i8, Sect, i8, BInbuf(21))

   !     variable namelengths and names

   !     initial char position is 4 * last integer position written
   cpos = 28
   DO i = 1, Vcount
      BInbuf(cpos + 1:cpos + 4) = transfer(Clen(i), BInbuf(cpos + 1:cpos + 4), 4)
      cpos = cpos + 4
      CALL cvarar(Clen(i), Chead(i), Clen(i), BInbuf(cpos + 1))
      cpos = cpos + Clen(i)
   END DO

   !     add record length to beginning and dummy to end
   reclen = cpos - 4
   CALL paklen(reclen, cpos)
   !     write record to exact length to maintain suppression of newline
   WRITE(recfmt, *) "(", cpos, "A1,$)"
   WRITE(Binu, recfmt)(BInbuf(i), i = 1, cpos)

   !      WRITE (BINU) 0,OPTYP,OPNO,SECT,
   !     $            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,VCOUNT)

END SUBROUTINE binhed


SUBROUTINE binrec(Binu, Optyp, Opno, Sect, Unitfg, Lev, Date, Vcount, Values)
   USE hspf_binary_buffer_state, ONLY: &
         binbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !!    Write a binary output data record for a section of an operation.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Binu
   CHARACTER(*), INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Opno
   CHARACTER(*), INTENT(IN) :: Sect
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN), DIMENSION(5) :: Date
   INTEGER, INTENT(IN) :: Vcount
   REAL, INTENT(IN), DIMENSION(Vcount) :: Values

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BINU   - fortran unit number of binary outout file
   !     OPTYP  - operation type
   !     OPNO   - operation ID number (LSID,RCHNO...)
   !     SECT   - model section (e.g. PWATER, HYDR..)
   !     UNITFG - unit system: 1-English, 2-Metric
   !     LEV    - output level: 2-PIVL, 3-Daily, 4-Monthly, 5-Annual
   !     DATE   - date and time of end of printout interval
   !     VCOUNT - number of variables output
   !     VALUES - array of variable values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cpos, i, i8, reclen, rpos
   CHARACTER(32) :: recfmt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cvarar, paklen

   !     + + + INCLUDES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i8 = 8

   !     create a record in the buffer

   !     record leader material

   !     leave room for record length to be filled in later
   !     record type for data is 1
   BInbuf(5:8) = transfer(1, BInbuf(5:8), 4)

   !     operation type
   CALL cvarar(i8, Optyp, i8, BInbuf(9))
   BInbuf(17:20) = transfer(Opno, BInbuf(17:20), 4)
   CALL cvarar(i8, Sect, i8, BInbuf(21))
   BInbuf(29:32) = transfer(Unitfg, BInbuf(29:32), 4)
   BInbuf(33:36) = transfer(Lev, BInbuf(33:36), 4)
   DO i = 1, 5
      BInbuf(4 * (9 + i - 1) + 1:4 * (9 + i)) = transfer(Date(i), BInbuf(1:4), 4)
   END DO

   !     variable values
   rpos = 14
   !     write (99,*) "OPER ",OPTYP,OPNO,DATE
   !     write (99,*) "  VCOUNT",VCOUNT
   DO i = 1, Vcount
      BInbuf(4 * (rpos + i - 1) + 1:4 * (rpos + i)) = transfer(Values(i), BInbuf(1:4), 4)
      !     write (99,*) "    ",I,VALUES(I)
   END DO
   !     write (99,*) "  ",(BINBUF(I),I=1,(RPOS+VCOUNT)*4)

   !     add record length to beginning and dummy to end
   reclen = (rpos + Vcount - 1) * 4
   cpos = reclen + 4
   CALL paklen(reclen, cpos)
   !     write record to exact length to maintain suppression of newline
   WRITE(recfmt, *) "(", cpos, "A1,$)"
   WRITE(Binu, recfmt)(BInbuf(i), i = 1, cpos)

   !      WRITE (BINU) 0,OPTYP,OPNO,SECT,
   !     $            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,VCOUNT)

END SUBROUTINE binrec


SUBROUTINE paklen(Len, Cpos)
   USE hspf_binary_buffer_state, ONLY: &
         binbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !!    Record length is packed into a 4-byte field, with last two bits added
   !!    to specify the number of bytes beyond the first that must be read.  I have no idea
   !!    why extra bytes up to 4 always seem to be specified, even though less than 4
   !!    would work in many cases.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(INOUT) :: Cpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - length of record, including RECLEN but not BACKPTR
   !     CPOS   - total length of buffer, including BACKPTR

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: field

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + INCLUDES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     create record length at beginning of buffer

   !     first multiply by 4 to shift left by 2 bits
   !     then add 3 to specify 3 more bytes
   field = Len * 4 + 3

   !     then pack one byte at a time.
   BInbuf(1) = transfer(mod(field, 256), BInbuf(1))
   BInbuf(2) = transfer(int(field / 256.0), BInbuf(1))
   BInbuf(3) = transfer(int(field / 256.0**2.0), BInbuf(1))
   BInbuf(4) = transfer(int(field / 256.0**3.0), BInbuf(1))

   !     now create back-pointer at end of record
   field = Cpos * 4 + 1
   IF (field >= 256**2.0) THEN
      !       three-byte back-pointer
      BInbuf(Cpos + 1) = transfer(int(field / 256.0**2.0), BInbuf(1))
      BInbuf(Cpos + 2) = transfer(int(field / 256.0), BInbuf(1))
      BInbuf(Cpos + 3) = transfer(mod(field, 256) + 1, BInbuf(1))
      Cpos = Cpos + 3
   ELSE IF (field >= 256) THEN
      !       two-byte back-pointer
      BInbuf(Cpos + 1) = transfer(int(field / 256.0), BInbuf(1))
      BInbuf(Cpos + 2) = transfer(mod(field, 256), BInbuf(1))
      Cpos = Cpos + 2
   ELSE
      !       one-byte back-pointer
      BInbuf(Cpos + 1) = transfer(field - 1, BInbuf(1))
      Cpos = Cpos + 1
   END IF

END SUBROUTINE paklen
!
!
!
MODULE hspf_binary_input
   !
   !     + + + PURPOSE + + +
   !!    Read from HSPF binary format file.
   !
   !     + + + HISTORY + + +
   !     2009/06/24 JLK - initial implementation
   !
   !     + + + MODULE VARIABLES + + +
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16, &
         INT8
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MMAXBINBUFF = 2, MMAXRECORDS = 100000
   !
   ! Derived Type definitions
   !
   TYPE header
      SEQUENCE
      CHARACTER(8) :: operationname
      INTEGER :: operationnumber
      CHARACTER(8) :: sectionname
      CHARACTER(24) :: id
      INTEGER :: datarecordstart(5), datarecordend(5)
      INTEGER :: datarecordcount(5)
      INTEGER :: recordindex, constituentcount
      INTEGER :: unitflag, datestart(6), dateend(6)
      INTEGER, ALLOCATABLE, DIMENSION(:, :) :: datarecordstart500
      CHARACTER(8), ALLOCATABLE, DIMENSION(:) :: constituents
   END TYPE header
   TYPE record
      SEQUENCE
      INTEGER :: startpos, endpos, recordtype, nextrecord, prevrecord
   END TYPE record
   TYPE bdata
      SEQUENCE
      TYPE(header), POINTER :: header
      INTEGER :: level
      INTEGER :: datestart(6)
      REAL, ALLOCATABLE, DIMENSION(:, :) :: values
   END TYPE bdata
   TYPE binaryfile
      SEQUENCE
      CHARACTER(128) :: filename
      INTEGER :: fileunit, recordcount, headercount
      TYPE(header), ALLOCATABLE, DIMENSION(:) :: headers
      TYPE(record) :: records(MMAXRECORDS)
      TYPE(bdata) :: bdata
   END TYPE binaryfile
   !
   ! Local variable declarations
   !
   TYPE(binaryfile), TARGET, DIMENSION(1) :: mbinaryfiles
   CHARACTER(1), DIMENSION(MMAXBINBUFF * 4) :: mbinbuffc
   CHARACTER(4), DIMENSION(MMAXBINBUFF) :: mbinbuffc4
   CHARACTER(8), DIMENSION(MMAXBINBUFF / 2) :: mbinbuffc8
   INTEGER, DIMENSION(MMAXBINBUFF) :: mbinbuffi
   INTEGER(KIND=INT8), DIMENSION(MMAXBINBUFF * 4) :: mbinbuffi1
   INTEGER(KIND=INT16), DIMENSION(MMAXBINBUFF * 2) :: mbinbuffi2
   REAL, DIMENSION(MMAXBINBUFF) :: mbinbuffr
   !
   ! End of declarations
   !
   !     EQUIVALENCE  (mBinBuffC,mBinBuffC4,mBinBuffC8,
   !    $              mBinBuffI,mBinBuffR,mBinBuffI1,mBinBuffI2)
   !
   !     TODO: support multiple BinaryFiles
   !
CONTAINS
   !
   !
   !

! SUBROUTINE init is unused by hspf90 and was moved to 'unused_by_hspf90/HBINUX.F90'


   !
   !
   !
   FUNCTION nextrecord(Abinaryfileindex, Apos)
      !
      ! Function and Dummy argument declarations
      !
      LOGICAL :: nextrecord
      INTEGER, INTENT(IN) :: Abinaryfileindex
      INTEGER, INTENT(INOUT) :: Apos
      !
      ! Local variable declarations
      !
      INTEGER :: c, h, lbytes, lrecordlength
      TYPE(binaryfile), POINTER :: lbinaryfile
      INTEGER, SAVE :: llengthlast
      !
      ! End of declarations
      !
      !
      !     + + + DUMMY ARGUMENTS + + +
      !
      !     + + + LOCAL VARIABLES + + +
      !
      lbinaryfile => MBinaryfiles(Abinaryfileindex)
      !     write(*,*) "NextRecord",aPos
      !
      IF (lbinaryfile%recordcount == 0) THEN
         llengthlast = 0
      ELSE
         c = 64
         READ(lbinaryfile%fileunit, END=100, POS=Apos) MBinbuffc(1)
         Apos = Apos + 1
         DO WHILE (llengthlast >= c)
            c = c * 256
            READ(lbinaryfile%fileunit, END=100, POS=Apos) MBinbuffc(1)
            Apos = Apos + 1
         END DO
      END IF
      READ(lbinaryfile%fileunit, END=100, POS=Apos) MBinbuffc(1)
      Apos = Apos + 1
      lbytes = mod(MBinbuffi(1), 4)
      lrecordlength = MBinbuffi(1) / 4
      c = 64
      h = lbytes + 1
      DO WHILE (lbytes > 0)
         READ(lbinaryfile%fileunit, END=100, POS=Apos) MBinbuffc(1)
         Apos = Apos + 1
         lbytes = lbytes - 1
         lrecordlength = lrecordlength + MBinbuffi(1) * c
         c = c * 256
      END DO
      READ(lbinaryfile%fileunit, END=100, POS=Apos) MBinbuffc(1)
      IF (MBinbuffi(1) == 0) lbinaryfile%headercount = lbinaryfile%headercount + 1
      lbinaryfile%recordcount = lbinaryfile%recordcount + 1
      lbinaryfile%records(lbinaryfile%recordcount)%startpos = Apos
      lbinaryfile%records(lbinaryfile%recordcount)%endpos = Apos + lrecordlength - 1
      lbinaryfile%records(lbinaryfile%recordcount)%recordtype = MBinbuffi(1)
      !      WRITE(*,*) "Record ", mRecordCount, aPos, lRecordLength,
      !     $            mBinBuffI(1),mHeaderCount
      llengthlast = lrecordlength + h
      Apos = Apos + lrecordlength
      nextrecord = .TRUE.
      RETURN
      100 nextrecord = .FALSE.
   END FUNCTION nextrecord


   !
   !
   !
! SUBROUTINE checkmember is unused by hspf90 and was moved to 'unused_by_hspf90/HBINUX.F90'


   !
   !
   !
   SUBROUTINE getbdata(Abinaryfileindex, Aoperationname, Aoperationnumber, Asectionname, Alevel, &
         & Aconstituent, Astartdate, Anumvalues, Avalues, Areturncode)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Abinaryfileindex
      CHARACTER(8), INTENT(IN) :: Aoperationname
      INTEGER, INTENT(IN) :: Aoperationnumber
      CHARACTER(8), INTENT(IN) :: Asectionname
      INTEGER, INTENT(IN) :: Alevel
      CHARACTER(8), INTENT(IN) :: Aconstituent
      INTEGER, INTENT(IN), DIMENSION(6) :: Astartdate
      INTEGER, INTENT(IN) :: Anumvalues
      REAL, INTENT(OUT), DIMENSION(*) :: Avalues
      INTEGER, INTENT(OUT) :: Areturncode
      !
      ! Local variable declarations
      !
      TYPE(binaryfile), POINTER :: lbinaryfile
      INTEGER :: ldatabaseindex, ldataindex, lfinalrecord, li1, lindex, lindexcons, lindexrecord, &
            & lnumvalues, lpos
      LOGICAL :: lhavecons, lhavedata, lhaveheader
      TYPE(header), POINTER :: lheader
      EXTERNAL timdif
      !
      ! End of declarations
      !
      !
      !     + + + DUMMY ARGUMENTS + + +
      !
      !     + + + ARGUMENT DEFINITIONS + + +
      !     aReturnCode - return status of request
      !                     0 - successful
      !                    -1 - no header match
      !                    -2 - level out of range
      !                    -3 - no data for level
      !                    -4 - no matching constituent
      !
      !     + + + LOCAL VARIABLES + + +
      !
      !     + + + END SPECIFICATIONS + + +
      !
      lbinaryfile => MBinaryfiles(Abinaryfileindex)
      li1 = 1
      !
      IF (allocated(lbinaryfile%bdata%values)) THEN
         !       already have some data, is it the right stuff?
         lheader => lbinaryfile%bdata%header
         IF ((Aoperationname == lheader%operationname) .AND. &
               & (Aoperationnumber == lheader%operationnumber) .AND. &
               & (Asectionname == lheader%sectionname)) THEN
            lhaveheader = .TRUE.
            IF (Alevel == lbinaryfile%bdata%level) THEN
               CALL timdif(lbinaryfile%bdata%datestart, Astartdate, Alevel + 1, li1, lindex)
               lnumvalues = ubound(lbinaryfile%bdata%values, 1)
               IF (lindex == 0 .AND. Anumvalues <= lnumvalues) THEN
                  lhavedata = .TRUE.
               ELSE
                  DEALLOCATE(lbinaryfile%bdata%values)
                  lhavedata = .FALSE.
               END IF
               !           TODO: check which time span we have
            ELSE
               DEALLOCATE(lbinaryfile%bdata%values)
               lhavedata = .FALSE.
            END IF
         ELSE
            DEALLOCATE(lbinaryfile%bdata%values)
            lhavedata = .FALSE.
            lhaveheader = .FALSE.
         END IF
      ELSE
         lhavedata = .FALSE.
         lhaveheader = .FALSE.
      END IF
      !
      Areturncode = 0
      IF (.NOT.lhaveheader) THEN
         Loop_1_1: DO lindex = 1, lbinaryfile%headercount
            lheader => lbinaryfile%headers(lindex)
            IF ((Aoperationname == lheader%operationname) .AND. &
                  & (Aoperationnumber == lheader%operationnumber) .AND. &
                  & (Asectionname == lheader%sectionname)) THEN
               lbinaryfile%bdata%header => lheader
               lhaveheader = .TRUE.
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
      !
      IF (.NOT.(lhaveheader)) THEN
         Areturncode = -1
      ELSE IF (.NOT.lhavedata) THEN
         IF (Alevel < 1 .OR. Alevel > 5) THEN
            Areturncode = -2
         ELSE IF (lheader%datarecordcount(Alevel) > 0) THEN
            !             figure out where to start reading
            CALL timdif(lheader%datestart, Astartdate, Alevel + 1, li1, ldatabaseindex)
            lnumvalues = lheader%datarecordcount(Alevel) - ldatabaseindex
            IF (lnumvalues > Anumvalues) lnumvalues = Anumvalues
            lfinalrecord = ldatabaseindex + lnumvalues
            ALLOCATE(lbinaryfile%bdata%values(lnumvalues, lheader%constituentcount))
            IF (ldatabaseindex < 500) THEN
               lindex = 0
               lindexrecord = lheader%datarecordstart(Alevel)
            ELSE
               lindex = ldatabaseindex / 500
               lindexrecord = lheader%datarecordstart500(lindex, Alevel)
            END IF
            ldataindex = lindex * 500
            DO WHILE (ldataindex < ldatabaseindex)
               ldataindex = ldataindex + 1
               lindexrecord = lbinaryfile%records(lindexrecord)%nextrecord
            END DO
            !
            lbinaryfile%bdata%datestart = Astartdate
            DO lindex = 1, lnumvalues
               DO lindexcons = 1, lheader%constituentcount
                  lpos = lbinaryfile%records(lindexrecord)%startpos + 48 + (lindexcons * 4)
                  READ(lbinaryfile%fileunit, POS=lpos) MBinbuffc4(1)
                  lbinaryfile%bdata%values(lindex, lindexcons) = MBinbuffr(1)
               END DO
               lindexrecord = lbinaryfile%records(lindexrecord)%nextrecord
            END DO
            lbinaryfile%bdata%level = Alevel
            lhavedata = .TRUE.
         ELSE
            Areturncode = -3
         END IF
      END IF
      !
      IF (lhavedata) THEN
         lhavecons = .FALSE.
         Loop_1_2: DO lindexcons = 1, lheader%constituentcount
            IF (Aconstituent == lheader%constituents(lindexcons)) THEN
               lhavecons = .TRUE.
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
         IF (lhavecons) THEN
            DO lindex = 1, Anumvalues
               Avalues(lindex) = lbinaryfile%bdata%values(lindex, lindexcons)
            END DO
         ELSE
            Areturncode = -4
         END IF
      END IF
      !
   END SUBROUTINE getbdata


   !
   !
   !
! SUBROUTINE getbdatatest is unused by hspf90 and was moved to 'unused_by_hspf90/HBINUX.F90'
   !
END MODULE hspf_binary_input
