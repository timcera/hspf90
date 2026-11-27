!     utwdt1.f 2.1 9/4/91

FUNCTION wdptcl(Prec, Poff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a pointer value from record number
   !  and the offset within the record.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Prec
   INTEGER, INTENT(IN) :: Poff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  PREC   - record number
   !  POFF   - offset within the record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wdptcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = Prec
   wdptcl = (i * 512) + Poff

END FUNCTION wdptcl


SUBROUTINE wdptsp(Ptr, Prec, Poff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  split up a pointer into record number and offset within record.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Ptr
   INTEGER, INTENT(INOUT) :: Prec
   INTEGER, INTENT(INOUT) :: Poff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  PTR    - pointer value
   !  PREC   - record number
   !  POFF   - offset within the record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Prec = Ptr / 512
   Poff = mod(Ptr, 512)

   !thj      IF (PREC .LT. 1 .OR. PREC .GT. 200000)
   IF ((Prec < 1) .OR. (Prec >= 2097152)) WRITE(*, *) " IN WDPTSP: PREC,POFF,PTR=", Prec, Poff, Ptr
END SUBROUTINE wdptsp


SUBROUTINE wbcwsp(Bcw, Nov, Tstep, Tcode, Compcd, Qualcd)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a block control word for a time-series type data set
   !  to determine the information stored in it.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Bcw
   INTEGER(KIND=INT32), INTENT(OUT) :: Nov
   INTEGER, INTENT(OUT) :: Tstep
   INTEGER, INTENT(OUT) :: Tcode
   INTEGER, INTENT(OUT) :: Compcd
   INTEGER, INTENT(OUT) :: Qualcd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  BCW    - block control word
   !  NOV    - number of data values in the block
   !  TSTEP  - time step of data block in TCODE units
   !  TCODE  - time units code
   !     1 - second
   !     2 - minute
   !     3 - hour
   !     4 - day
   !     5 - month
   !     6 - year
   !     7 - century
   !  COMPCD - compression code
   !     1 - compressed block of data
   !     2 - uncompressed block of data
   !  QUALCD - quality code, 0 <= QUALCD <= 31

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: tmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tmp = Bcw
   IF (tmp < 0) THEN
      !     neg value, integers are in 2's comp form
      tmp = -tmp
      Nov = 65536 - (tmp / 65536) - 1
      Tstep = 64 - mod((tmp / 1024), 64) - 1
      Tcode = 8 - mod((tmp / 128), 8) - 1
      Compcd = 4 - mod((tmp / 32), 4) - 1
      Qualcd = 32 - mod(tmp, 32)
   ELSE
      Nov = (tmp / 65536)
      Tstep = mod((tmp / 1024), 64)
      Tcode = mod((tmp / 128), 8)
      Compcd = mod((tmp / 32), 4)
      Qualcd = mod(tmp, 32)
   END IF

END SUBROUTINE wbcwsp


FUNCTION wbcwcl(Nov, Tstep, Tcode, Compcd, Qualcd)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a block control word for time-series type data.
   !  Returns a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Nov
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(IN) :: Compcd
   INTEGER, INTENT(IN) :: Qualcd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NOV    - number of data values in the block
   !  TSTEP  - time step of data block in TCODE units
   !  TCODE  - time units code
   !     1 - second
   !     2 - minute
   !     3 - hour
   !     4 - day
   !     5 - month
   !     6 - year
   !     7 - century
   !  COMPCD - compression code
   !     1 - compressed block of data
   !     2 - uncompressed block of data
   !  QUALCD - quality code, 0 <= QUALCD <= 31

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcw

   !  + + + FUNCTIONS + + +
   INTEGER :: wbcwcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Nov <= 0 .OR. Nov > 65535 .OR. Tstep < 0 .OR. Tstep > 63 .OR. Tcode < 0 .OR. Tcode > 7 .OR. &
         & Compcd < 0 .OR. Compcd > 3 .OR. Qualcd < 0 .OR. Qualcd > 31) THEN
      !     bad value, cant make a BCW
      bcw = 0
   ELSE
      bcw = Nov * 65536 + Tstep * 1024 + Tcode * 128 + Compcd * 32 + Qualcd
   END IF

   wbcwcl = bcw

END FUNCTION wbcwcl


SUBROUTINE wdatsp(Datwrd, Dat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a WDMS date word.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Datwrd
   INTEGER, INTENT(OUT), DIMENSION(4) :: Dat

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DATWRD - date in compressed format
   !  DAT    - date (year, month, day, hour)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  year
   Dat(1) = mod((Datwrd / 16384), 131072)
   !  month
   Dat(2) = mod((Datwrd / 1024), 16)
   !  day
   Dat(3) = mod((Datwrd / 32), 32)
   !  hour
   Dat(4) = mod(Datwrd, 32)

END SUBROUTINE wdatsp


FUNCTION wdatcl(Dat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a date in compressed format from
   !  its components (year- hour).  Returns a 0 if
   !  any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(4) :: Dat

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DAT    - date (year, month, day, hour)
   !     0 <= hour <= 24

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: datwrd, day, hour, month, year

   !  + + + FUNCTIONS + + +
   INTEGER :: wdatcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   year = Dat(1)
   month = Dat(2)
   day = Dat(3)
   hour = Dat(4)
   IF (year <= 0 .OR. year > 131071 .OR. month <= 0 .OR. month > 12.0 .OR. day <= 0 .OR. day > 31 &
         .OR. &
         & hour < 0 .OR. hour > 24) THEN
      !     bad value, cant make a date word
      datwrd = 0
   ELSE
      datwrd = year * 16384 + month * 1024 + day * 32 + hour
   END IF

   wdatcl = datwrd

END FUNCTION wdatcl


FUNCTION wtbicl(Msflid, Mclu, Mgrp)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate the identifier for a table type data set.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), INTENT(IN), DIMENSION(2) :: Msflid
   INTEGER, INTENT(IN) :: Mclu
   INTEGER, INTENT(IN) :: Mgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MSFLID - message file name id
   !  MCLU   - message file cluster for table
   !  MGRP   - message file group number for table

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wtbicl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = ichar(Msflid(1))
   i = i * 256 + ichar(Msflid(2))
   i = i * 256 + Mclu - 1
   wtbicl = i * 128 + Mgrp - 1

END FUNCTION wtbicl


SUBROUTINE wtbisp(Tabid, Msflid, Mclu, Mgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up an identifier for a table type
   !  data set into its components.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tabid
   CHARACTER(1), INTENT(OUT), DIMENSION(2) :: Msflid
   INTEGER, INTENT(OUT) :: Mclu
   INTEGER, INTENT(OUT) :: Mgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TABID  - table identifier
   !  MSFLID - message file name id
   !  MCLU   - message file cluster for table
   !  MGRP   - message file group number for table

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Msflid(1) = char(Tabid / 8388608)
   Msflid(2) = char(mod((Tabid / 32768), 256))
   Mclu = mod((Tabid / 128), 256) + 1
   Mgrp = mod(Tabid, 128) + 1

END SUBROUTINE wtbisp


FUNCTION wtbdcl(Tabind, Nrow, Ncol, Next)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate the table dimension for a table type data set.
   !  Returns a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tabind
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Ncol
   INTEGER, INTENT(IN) :: Next

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TABIND - table index number, 0 < TABIND <= 128
   !  NROW   - number of rows in table, 0 < NROW <= 512
   !  NCOL   - space for each column(words), 0 < NCOL <= 128
   !  NEXT   - amount of table extension space (words), 0 < NEXT <= 255

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wtbdcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Tabind <= 0 .OR. Tabind > 128 .OR. Nrow <= 0 .OR. Nrow > 512.0 .OR. Ncol <= 0 .OR. Ncol > &
         128 &
         .OR. &
         & Next < 0 .OR. Next > 255) THEN
      !     bad parameter, cant make a table dimension word
      i = 0
   ELSE
      i = ((Tabind - 1) * 16777216) + ((Nrow - 1) * 32768) + ((Ncol - 1) * 256) + Next
   END IF

   wtbdcl = i

END FUNCTION wtbdcl


SUBROUTINE wtbdsp(Tabdim, Tabind, Nrow, Ncol, Next)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up dimension variable for table type
   !  data set into its components.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tabdim
   INTEGER, INTENT(OUT) :: Tabind
   INTEGER, INTENT(OUT) :: Nrow
   INTEGER, INTENT(OUT) :: Ncol
   INTEGER, INTENT(OUT) :: Next

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TABDIM - table dimension variable
   !  TABIND - table index number
   !  NROW   - number of rows in table
   !  NCOL   - space for each column(words)
   !  NEXT   - amount of table extension space (words)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Tabind = (Tabdim / 16777216) + 1
   Nrow = mod((Tabdim / 32768), 512) + 1
   Ncol = mod((Tabdim / 256), 128) + 1
   Next = mod(Tabdim, 256)

END SUBROUTINE wtbdsp


SUBROUTINE wbcwsq(Bcw, Nov, Tstep, Tcode, Compcd, Qualcd)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a block control word for time-series type data set.
   !  Adjusts TSTEP and NOV for faster operation, if possible.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Bcw
   INTEGER(KIND=INT32), INTENT(INOUT) :: Nov
   INTEGER, INTENT(INOUT) :: Tstep
   INTEGER, INTENT(OUT) :: Tcode
   INTEGER, INTENT(OUT) :: Compcd
   INTEGER, INTENT(OUT) :: Qualcd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  BCW    - block control word
   !  NOV    - number of data values in the block
   !  TSTEP  - time step of data block in TCODE units
   !  TCODE  - time units code
   !     1 - second
   !     2 - minute
   !     3 - hour
   !     4 - day
   !     5 - month
   !     6 - year
   !     7 - century
   !  COMPCD - compression code
   !     1 - compressed block of data
   !     2 - uncompressed block of data
   !  QUALCD - quality code, 0 <= QUALCD <= 31

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wbcwsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wbcwsp(Bcw, Nov, Tstep, Tcode, Compcd, Qualcd)

   IF (Compcd == 1) THEN
      !     try to adjust units and timestep for faster operation
      donfg = 0
      Loop_1_1: DO
         IF (mod(Nov, 7) == 0 .AND. Tstep < 4000) THEN
            Tstep = Tstep * 7
            Nov = Nov / 7
         ELSE IF (mod(Nov, 5) == 0 .AND. Tstep < 6000) THEN
            Tstep = Tstep * 5
            Nov = Nov / 5
         ELSE IF (mod(Nov, 3) == 0 .AND. Tstep < 10000) THEN
            Tstep = Tstep * 3
            Nov = Nov / 3
         ELSE IF (mod(Nov, 2) == 0 .AND. Tstep < 15000) THEN
            Tstep = Tstep * 2
            Nov = Nov / 2
         ELSE
            !           no more adjustment possible
            donfg = 1
         END IF
         IF (donfg/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE wbcwsq


FUNCTION wmsbcv(Classl, Id, Order, Tlen)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a block control word for message type data set.
   !  Returns a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Classl
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(IN) :: Order
   INTEGER, INTENT(IN) :: Tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CLASSL  - class of information
   !     1 - 1-dimensional parameter
   !     2 - 2-dimensional parameter
   !     3 - text
   !     4 - menu
   !     5 - file
   !  ID     - id for portion of group
   !     examples:
   !     CLASS  ID  Description
   !       1     4  default value for parameter field
   !       4     6  help for menu screen
   !       5     3  status of file
   !  ORDER  - order of information
   !  TLEN   - total number of characters in the block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wmsbcv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Classl <= 0 .OR. Classl > 16 .OR. Id < 0 .OR. Id > 64 .OR. Order < 0 .OR. Order > 64 .OR. &
         Tlen < 0 .OR. &
         & Tlen > 32768) THEN
      !     bad parameter, cant make message block control word
      i = 0
   ELSE
      i = (Classl * 134217728) + (Id * 2097152) + (Order * 32768) + Tlen
   END IF

   wmsbcv = i

END FUNCTION wmsbcv


SUBROUTINE wmsbcs(Qword, Classl, Id, Order, Tlen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a block control word for a message
   !  type data set into its components.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Qword
   INTEGER, INTENT(OUT) :: Classl
   INTEGER, INTENT(OUT) :: Id
   INTEGER, INTENT(OUT) :: Order
   INTEGER, INTENT(OUT) :: Tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  QWORD  - message type dataset block control word
   !  CLASSL  - class of information
   !     1 - 1-dimensional parameter
   !     2 - 2-dimensional parameter
   !     3 - text
   !     4 - menu
   !     5 - file
   !  ID     - id for portion of group
   !     examples:
   !     CLASS  ID  Description
   !       1     4  default value for parameter field
   !       4     6  help for menu screen
   !       5     3  status of file
   !  ORDER  - order of information
   !  TLEN   - total number of characters in the block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Classl = (Qword / 134217728)
   Id = mod((Qword / 2097152), 64)
   Order = mod((Qword / 32768), 64)
   Tlen = mod(Qword, 32768)

END SUBROUTINE wmsbcs


FUNCTION wmsmnv(Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters for a message
   !  type data-set menu.  Returns a 0 if any one of the
   !  components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IVAL   - components of the word
   !     (1)- default response value, 0 < IVAL(1) <= 64
   !     (2)- response length, 0 < IVAL(2) <= 64
   !     (3)- number menu options flag
   !     0 - no numbers
   !     1 - numbers
   !     (4)- width of columns, 0 < IVAL(4) <= 128
   !     (5)- length of columns, 0 < IVAL(5) <= 16

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wmsmnv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ival(1) < 0 .OR. Ival(1) > 64 .OR. Ival(2) < 0 .OR. Ival(2) > 64 .OR. Ival(3) < 0 .OR. Ival(&
         3) &
         & > 1 .OR. Ival(4) < 0 .OR. Ival(4) > 128 .OR. Ival(5) < 0 .OR. Ival(5) > 16) THEN
      !     bad parameter value
      i = 0
   ELSE
      i = (Ival(1) * 262144) + (Ival(2) * 4096) + (Ival(3) * 2048) + (Ival(4) * 16) + Ival(5)
   END IF

   wmsmnv = i

END FUNCTION wmsmnv


SUBROUTINE wmsmns(Imnval, Idef, Ilen, Innu, Iwid, Icol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing integer parameters
   !  for a message type data-set menu.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Imnval
   INTEGER, INTENT(OUT) :: Idef
   INTEGER, INTENT(OUT) :: Ilen
   INTEGER, INTENT(OUT) :: Innu
   INTEGER, INTENT(OUT) :: Iwid
   INTEGER, INTENT(OUT) :: Icol

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IMNVAL - the word
   !  IDEF   - default response value
   !  ILEN   - response length
   !  INNU   - nonumber option
   !     0 - no numbers
   !     1 - numbers
   !  IWID   - width of columns
   !  ICOL   - length of columns

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Idef = (Imnval / 262144)
   Ilen = mod((Imnval / 4096), 64)
   Innu = mod((Imnval / 2048), 2)
   Iwid = mod((Imnval / 16), 128)
   Icol = mod(Imnval, 16)

END SUBROUTINE wmsmns


FUNCTION wmspiv(Ivl1, Ivl2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word from two integer values
   !  (1st value- 16 bits, 2nd- 15 bits).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ivl1
   INTEGER, INTENT(IN) :: Ivl2

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IVL1   - first integer value, 0 <= IVL1 <= 65536
   !  IVL2   - second integer value, 0 <= IVL2 <= 32768

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wmspiv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ivl1 < 0 .OR. Ivl1 > 65536 .OR. Ivl2 < 0 .OR. Ivl2 > 32768) THEN
      !     bad parameter
      i = 0
   ELSE
      i = (Ivl1 * 32768) + Ivl2
   END IF

   wmspiv = i

END FUNCTION wmspiv


SUBROUTINE wmspis(Ival, Ivl1, Ivl2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word into two integer values.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ival
   INTEGER, INTENT(OUT) :: Ivl1
   INTEGER, INTENT(OUT) :: Ivl2

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IVAL   - the word
   !  IVL1   - 1st integer value
   !  IVL2   - 2nd integer value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + DUMMY ARUGMENTS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ivl1 = Ival / 32768
   Ivl2 = mod(Ival, 32768)

END SUBROUTINE wmspis


FUNCTION wmsp2v(Ftyp, Flen, Forder, Fprot, Fcol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters for a message
   !  type data-set PRM2 class screen.  Return a 0 if any
   !  one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ftyp
   INTEGER, INTENT(IN) :: Flen
   INTEGER, INTENT(IN) :: Forder
   INTEGER, INTENT(IN) :: Fprot
   INTEGER, INTENT(IN) :: Fcol

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FTYP   - data field type, 0 <= FTYP <= 16
   !     1 - integer
   !     2 - real
   !     3 - double precision
   !     4 - character
   !  FLEN   - data field length, 0 <= FLEN <= 128
   !  FORDER - data field ordering, 0 <= FORDER <= 4
   !     0 - no ordering
   !     1 - ascending order
   !     2 - descending order
   !  FPROT  - data field protection, 0 <= FPROT <= 4
   !     0 - no protection
   !     1 - value must be in specified range
   !     2 - value may not be modified
   !  FCOL   - data field starting column, 0 <= FCOL <= 128

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wmsp2v

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ftyp < 0 .OR. Ftyp > 16 .OR. Flen < 0 .OR. Flen > 128 .OR. Forder < 0 .OR. Forder > 4 .OR. &
         & Fprot < 0 .OR. Fprot > 4 .OR. Fcol < 0 .OR. Fcol > 128) THEN
      !     bad parameter value
      i = 0
   ELSE
      i = (Ftyp * 262144) + (Flen * 2048) + (Forder * 512) + (Fprot * 128) + Fcol
   END IF

   wmsp2v = i

END FUNCTION wmsp2v


SUBROUTINE wmsp2s(Ip2val, Ftyp, Flen, Forder, Fprot, Fcol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing integer parameters for
   !  a message type data-set PRM2 screen.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ip2val
   INTEGER, INTENT(OUT) :: Ftyp
   INTEGER, INTENT(OUT) :: Flen
   INTEGER, INTENT(OUT) :: Forder
   INTEGER, INTENT(OUT) :: Fprot
   INTEGER, INTENT(OUT) :: Fcol

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IP2VAL - the word
   !  FTYP   - data field type
   !  FLEN   - data field length
   !  FORDER - data field ordering
   !  FPROT  - data field protection
   !  FCOL   - data field starting column

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ftyp = (Ip2val / 262144)
   Flen = mod((Ip2val / 2048), 128)
   Forder = mod((Ip2val / 512), 4)
   Fprot = mod((Ip2val / 128), 4)
   Fcol = mod(Ip2val, 128)

END SUBROUTINE wmsp2s


FUNCTION wdlicv(Itype, Att1, Att2, Blcnt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters for
   !  a vector (DLG) type data set.  Return a 0
   !  if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Itype
   INTEGER, INTENT(IN) :: Att1
   INTEGER, INTENT(IN) :: Att2
   INTEGER, INTENT(IN) :: Blcnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ITYPE  - vector (DLG) data type, 0 <= ITYPE <= 3
   !     1- Line
   !     2- Area
   !     3- Node
   !  ATT1   - major attribute, 0 <= ATT1 <= 1023
   !  ATT2   - minor attribute, 0 <= ATT2 <= 2047
   !  BLCNT  - number of blocks in group, 0 <= BLCNT <= 255

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wdlicv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Itype < 0 .OR. Itype > 3 .OR. Att1 < 0 .OR. Att1 > 1023 .OR. Att2 < 0 .OR. Att2 > 2047 .OR. &
         & Blcnt < 0 .OR. Blcnt > 255) THEN
      !     bad paramter value
      i = 0
   ELSE
      i = (Itype * 536870912) + (Att1 * 524288) + (Att2 * 256) + Blcnt
   END IF

   wdlicv = i

END FUNCTION wdlicv


SUBROUTINE wdlisp(Iword, Itype, Att1, Att2, Blcnt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing parameters for
   !  a vector (DLG) type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iword
   INTEGER, INTENT(OUT) :: Itype
   INTEGER, INTENT(OUT) :: Att1
   INTEGER, INTENT(OUT) :: Att2
   INTEGER, INTENT(OUT) :: Blcnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IWORD  - DLG parameters integer word
   !  ITYPE  - DLG data type
   !     1- Line
   !     2- Area
   !     3- Node
   !  ATT1   - major attribute
   !  ATT2   - minor attribute
   !  BLCNT  - count of blocks

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Itype = (Iword / 536870912)
   Att1 = mod((Iword / 524288), 1024)
   Att2 = mod((Iword / 256), 2048)
   Blcnt = mod(Iword, 256)

END SUBROUTINE wdlisp


FUNCTION wdlbcv(Id, Dtype, Inum, Ilen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a block control word for vector (DLG) type data set.
   !  Return a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(IN) :: Dtype
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ilen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ID     - block type, 0 <= ID <= 15
   !     1- integer number
   !     2- coordinatess
   !     3- associated table
   !  DTYPE  - vector (DLG) data type, 0 <= DTYPE <= 3
   !     1- line
   !     2- area
   !     3- node
   !  INUM   - internal number, 0 <= INUM <= 4095
   !  ILEN   - length of information in block, 0 <= INUM <= 8191

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wdlbcv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Id < 0 .OR. Id > 15 .OR. Dtype < 0 .OR. Dtype > 3 .OR. Inum < 0 .OR. Inum > 4095 .OR. Ilen <&
         0 .OR. &
         & Ilen > 8191) THEN
      !     bad paramter value
      i = 0
   ELSE
      i = (Id * 134217728) + (Dtype * 33554432) + (Inum * 8192) + Ilen
   END IF

   wdlbcv = i

END FUNCTION wdlbcv


SUBROUTINE wdlbsp(Bword, Id, Dtype, Inum, Ilen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a block control word for vector (DLG) type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Bword
   INTEGER, INTENT(OUT) :: Id
   INTEGER, INTENT(OUT) :: Dtype
   INTEGER, INTENT(OUT) :: Inum
   INTEGER, INTENT(OUT) :: Ilen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  BWORD  - block control word
   !  ID     - block type
   !     1- integer number
   !     2- coordinates
   !     3- associated table
   !  DTYPE  - vector (DLG) data type
   !     1- line
   !     2- area
   !     3- node
   !  INUM   - internal number
   !  ILEN   - length of information in block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Id = (Bword / 134217728)
   Dtype = mod((Bword / 33554432), 4)
   Inum = mod((Bword / 8192), 4096)
   Ilen = mod(Bword, 8192)

END SUBROUTINE wdlbsp


FUNCTION wattcl(Attyp, Atlen, Atuse, Atupd)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters for attribute type
   !  data set.  Return a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Attyp
   INTEGER, INTENT(IN) :: Atlen
   INTEGER, INTENT(IN), DIMENSION(10) :: Atuse
   INTEGER, INTENT(IN) :: Atupd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ATTYP  - attribute type, 0 <= ATTYP <= 8
   !     1- integer
   !     2- real
   !     3- character
   !  ATLEN  - attribute length, 1 <= ATLEN <= 128
   !  ATTYP= 1 or 2 - number of words
   !  ATTYP= 3 - number of characters
   !  ATUSE  - array of indicator flags for data-set
   !           attribute usage, ATUSE(n) = 0, 1, or 2
   !     0 - attribute not allowed for data-set type
   !     1 - attribute optional for data-set type
   !     2 - attribute required for data-set type
   !  ATUPD  - attribute update flag, ATPUD = 0 or 1
   !     0 - don't update attribute
   !     1 - update attribute if data exists

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, iexp, itmp

   !  + + + FUNCTIONS + + +
   INTEGER :: wattcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Attyp < 1 .OR. Attyp > 8 .OR. Atlen < 1 .OR. Atlen > 128 .OR. Atupd < 0 .OR. Atupd > 1) THEN
      !     bad parameter value
      i = 0
   ELSE
      itmp = 0
      iexp = 262144
      DO i = 1, 10
         itmp = itmp + iexp * Atuse(i)
         iexp = iexp / 4
      END DO
      i = (Attyp - 1) * 268435456 + Atlen * 2097152 + itmp * 2 + Atupd
   END IF

   wattcl = i

END FUNCTION wattcl


SUBROUTINE wattsp(Iatvl, Attyp, Atlen, Atuse, Atupd)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing parameters for
   !  attribute type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iatvl
   INTEGER, INTENT(OUT) :: Attyp
   INTEGER, INTENT(OUT) :: Atlen
   INTEGER, INTENT(OUT) :: Atuse
   INTEGER, INTENT(OUT) :: Atupd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IATVL  - attribute parameters integer word
   !  ATTYP  - attribute type
   !     1- integer
   !     2- real
   !     3- character
   !  ATLEN  - attribute length
   !  ATTYP= 1 or 2 - number of words
   !  ATTYP= 3 - number of characters
   !  ATUSE  - array of indicator flags for data-set attribute usage
   !     0 - attribute not allowed for data-set type
   !     1 - attribute optional for data-set type
   !     2 - attribute required for data-set type
   !  ATUPD  - attribute update flag
   !     0 - don't update attribute
   !     1 - update attribute if data exists

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Attyp = Iatvl / 268435456 + 1
   Atlen = mod((Iatvl / 2097152), 128)
   Atuse = mod((Iatvl / 2), 1048576)
   Atupd = mod(Iatvl, 2)

END SUBROUTINE wattsp


SUBROUTINE wattus(Atuswd, Atuse)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up word containing array of indicator flags
   !  for dataset attribute usage.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Atuswd
   INTEGER, INTENT(OUT), DIMENSION(10) :: Atuse

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ATUSWD - attribute usage word
   !  ATUSE  - array of indicator flags for data-set attribute usage
   !     0 - attribute not allowed for data-set type
   !     1 - attribute optional for data-set type
   !     2 - attribute required for data-set type

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, iexp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   iexp = 262144
   DO i = 1, 10
      Atuse(i) = mod((Atuswd / iexp), 4)
      iexp = iexp / 4
   END DO

END SUBROUTINE wattus


FUNCTION watwdc(Ival1, Ival2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters
   !  for attribute type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ival1
   INTEGER, INTENT(IN) :: Ival2

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IVAL1  - either last 2 characters of name or
   !           id of info, 0 <= IVAL1 <= 4194304
   !  IVAL2  - either attribute index or
   !           length of info, 0 <= IVAL2 <= 512

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: watwdc

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ival1 < 0 .OR. Ival1 > 4194304 .OR. Ival2 < 0 .OR. Ival2 > 512) THEN
      i = 0
   ELSE
      i = (Ival1 * 512) + Ival2
   END IF

   watwdc = i

END FUNCTION watwdc


SUBROUTINE watwds(Iword, Ival1, Ival2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing parameters for attribute type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iword
   INTEGER, INTENT(OUT) :: Ival1
   INTEGER, INTENT(OUT) :: Ival2

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IWORD  - attribute parameters integer word
   !  IVAL1  - either last 2 characters of name or id of info
   !  IVAL2  - either attribute index or length of info

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ival1 = Iword / 512
   Ival2 = mod(Iword, 512)

END SUBROUTINE watwds


FUNCTION wstgcl(Stmin, Stsec, Tunits, Tstep, Nov)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a block control word for space-time type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stmin
   INTEGER, INTENT(IN) :: Stsec
   INTEGER, INTENT(IN) :: Tunits
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Nov

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STMIN  - starting time of group-minutes, 0 <= STMIN <= 60
   !  STSEC  - starting time of group-seconds, 0 <= STSEC <= 60
   !  TUNITS - time units of group, 0 <= TUNITS <= 7
   !  TSTEP  - time step of group, 0 <= STMIN <= 63
   !  NOV    - number of values in group, 0 < STMIN <= 1023

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: gcw

   !  + + + FUNCTIONS + + +
   INTEGER :: wstgcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Stmin < 0 .OR. Stmin > 60 .OR. Stsec < 0 .OR. Stsec > 60 .OR. Tunits < 0 .OR. Tunits > 7 &
         .OR. &
         & Tstep < 0 .OR. Tstep > 63 .OR. Nov <= 0 .OR. Nov > 1023) THEN
      !     bad parameter, cant make group info control word
      gcw = 0
   ELSE
      gcw = Stmin * 33554432 + Stsec * 524288 + Tunits * 65536 + Tstep * 1024 + Nov
   END IF

   wstgcl = gcw

END FUNCTION wstgcl


SUBROUTINE wstgsp(Gcw, Stmin, Stsec, Tunits, Tstep, Nov)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a block control word for space-time type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Gcw
   INTEGER, INTENT(OUT) :: Stmin
   INTEGER, INTENT(OUT) :: Stsec
   INTEGER, INTENT(OUT) :: Tunits
   INTEGER, INTENT(OUT) :: Tstep
   INTEGER, INTENT(OUT) :: Nov

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GCW    - block control word
   !  STMIN  - starting time of group-minutes
   !  STSEC  - starting time of group-seconds
   !  TUNITS - time units of group
   !  TSTEP  - time step of group
   !  NOV    - number of values in group

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: tmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tmp = Gcw
   Stmin = (tmp / 33554432)
   Stsec = mod((tmp / 524288), 64)
   Tunits = mod((tmp / 65536), 8)
   Tstep = mod((tmp / 1024), 64)
   Nov = mod(tmp, 1024)

END SUBROUTINE wstgsp


FUNCTION wmspov(Opset, Opstno, Opdef, Opwid, Ophide, Opbox)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters for a message
   !  type data-set PRM1 screen data field of type Option.
   !  Return a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opset
   INTEGER, INTENT(IN) :: Opstno
   INTEGER, INTENT(IN) :: Opdef
   INTEGER, INTENT(IN) :: Opwid
   INTEGER, INTENT(IN) :: Ophide
   INTEGER, INTENT(IN) :: Opbox

   !  + + + ARGUMENT DEFINITIONS + + +
   !  OPSET  - set number for this option field, 0 <= OPSET <= 64
   !  OPSTNO - order number within set of this field, 0 <= OPSTNO <= 64
   !  OPDEF  - default value of option field, 0 <= OPDEF <= 1
   !     0 - OFF, 1 - ON
   !  OPWID  - width of field to highlight, 0 <= OPWID <= 128
   !  OPHIDE - flag indicating field is to be hidden on output, 0 <= OPHIDE <=1
   !  OPBOX  - flag indicating to draw box next to field, 0 <= OPBOX <= 1
   !     0 - do not draw box
   !     1 - draw box to left of option field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wmspov

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Opset < 0 .OR. Opset > 64 .OR. Opstno < 0 .OR. Opstno > 64 .OR. Opdef < 0 .OR. Opdef > 1 &
         .OR. Opwid < 0 .OR. Opwid > 128 .OR. Ophide < 0 .OR. Ophide > 1 .OR. Opbox < 0 &
         .OR. Opbox > 1) THEN
      !     bad parameter value
      i = 0
   ELSE
      i = (Opset * 65536) + (Opstno * 1024) + (Opdef * 512) + (Opwid * 4) + (Ophide * 2) + Opbox
   END IF

   wmspov = i

END FUNCTION wmspov


SUBROUTINE wmspos(Iopval, Opset, Opstno, Opdef, Opwid, Ophide, Opbox)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing integer parameters for
   !  a message type data-set PRM1 screen option type field.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopval
   INTEGER, INTENT(OUT) :: Opset
   INTEGER, INTENT(OUT) :: Opstno
   INTEGER, INTENT(OUT) :: Opdef
   INTEGER, INTENT(OUT) :: Opwid
   INTEGER, INTENT(OUT) :: Ophide
   INTEGER, INTENT(OUT) :: Opbox

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPVAL - the word
   !  OPSET  - set number for this option field
   !  OPSTNO - order number within set of this field, 0 <= OPSTNO <= 64
   !  OPDEF  - default value of option field
   !     0 - OFF, 1 - ON
   !  OPWID  - width of field to highlight
   !  OPHIDE - flag indicating field is to be hidden on output,
   !     0 - don't hide field
   !     1 - hide field
   !  OPBOX  - flag indicating to draw box next to field,
   !     0 - do not draw box
   !     1 - draw box to left of option field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Opset = (Iopval / 65536)
   Opstno = mod((Iopval / 1024), 64)
   Opdef = mod((Iopval / 512), 2)
   Opwid = mod((Iopval / 4), 128)
   Ophide = mod((Iopval / 2), 2)
   Opbox = mod(Iopval, 2)

END SUBROUTINE wmspos


FUNCTION wopwdc(Ival1, Ival2, Ival3, Ival4)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a word containing parameters for conditionals on
   !  option type data fields (generic for 4 values of 7 bits each).
   !  Return a 0 if any one of the components is invalid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ival1
   INTEGER, INTENT(IN) :: Ival2
   INTEGER, INTENT(IN) :: Ival3
   INTEGER, INTENT(IN) :: Ival4

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IVAL1  - first value in word, 0 <= IVAL1 <= 128
   !  IVAL2  - second value in word, 0 <= IVAL2 <= 128
   !  IVAL3  - third value in word, 0 <= IVAL3 <= 128
   !  IVAL4  - fourth value in word, 0 <= IVAL4 <= 128

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: wopwdc

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ival1 < 0 .OR. Ival1 > 128 .OR. Ival2 < 0 .OR. Ival2 > 128 .OR. Ival3 < 0 .OR. Ival3 > 128 &
         .OR. &
         & Ival4 < 0 .OR. Ival4 > 128) THEN
      !     bad parameter value
      i = 0
   ELSE
      i = (Ival1 * 2097152) + (Ival2 * 16384) + (Ival3 * 128) + Ival4
   END IF

   wopwdc = i

END FUNCTION wopwdc


SUBROUTINE wopwds(Opword, Ival1, Ival2, Ival3, Ival4)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Split up a word containing integer parameters for conditionals
   !  for option type data fields (generic for 4 values of 7 bits each).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opword
   INTEGER, INTENT(OUT) :: Ival1
   INTEGER, INTENT(OUT) :: Ival2
   INTEGER, INTENT(OUT) :: Ival3
   INTEGER, INTENT(OUT) :: Ival4

   !  + + + ARGUMENT DEFINITIONS + + +
   !  OPWORD - the word
   !  IVAL1  - first value in word, 0 <= IVAL1 <= 128
   !  IVAL2  - second value in word, 0 <= IVAL2 <= 128
   !  IVAL3  - third value in word, 0 <= IVAL3 <= 128
   !  IVAL4  - fourth value in word, 0 <= IVAL4 <= 128

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ival1 = (Opword / 2097152)
   Ival2 = mod((Opword / 16384), 128)
   Ival3 = mod((Opword / 128), 128)
   Ival4 = mod(Opword, 128)

END SUBROUTINE wopwds
