!
PROGRAM hspfbat
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Batch HSPF, file management and system dependent stuff here,
   !  then call generic code shared with interactive

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: acc, stat
   CHARACTER(64) :: cline, fname, versn
   CHARACTER(1) :: comma, space
   INTEGER, DIMENSION(15) :: files
   CHARACTER(256) :: filnam, hmsnam
   CHARACTER(30) :: frmt
   INTEGER :: i, i0, i1, icomma, iopt, ispace, messu, rcl, retcod, sclu, sgrp, slen, usrfl
   INTEGER, EXTERNAL :: lenstr, strfnd
   EXTERNAL dssclo, filblk, filopn, get_hspf_msg_file, hdmesc, hdmesi, hdmest, hspf, scclal, &
         & uciinp, wdbfin, wdbopn, xgtarg, zipi

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'VERSN.INC'

   !  + + + END SPECIFICATIONS + + +

   !  version info and unix what info

   OPEN(UNIT = 99, FILE="error.fil")

   !  initialize wdm file common block
   CALL wdbfin

   !  get command line - this is a system-specific routine
   cline = "hspfuci.inp"
   CALL xgtarg(cline)

   !  parse command line to get input filename - must be first argument
   i = 64
   i1 = 1
   comma = ","
   space = " "
   slen = lenstr(i, cline)
   icomma = strfnd(slen, cline, i1, comma) - 1
   ispace = strfnd(slen, cline, i1, space) - 1
   IF (icomma < 0) icomma = slen
   IF (ispace < 0) ispace = slen
   slen = min(icomma, ispace)
   filnam = cline(1:slen)

   !  open message file
   i = 1
   CALL get_hspf_msg_file(hmsnam)
   CALL wdbopn(MESSFL, hmsnam, i, retcod)
   IF (retcod/=0) THEN
      !     problem with opening message file, prompt for other file name
      WRITE(*, *) "Problem:", retcod, MESSFL, i, " with ", hmsnam
      WRITE(*, *)
      WRITE(*, *) "NAME OF WDM MESSAGE FILE: "
      READ(*, 99001) fname

      !  + + + INPUT FORMATS + + +
      99001 FORMAT(a64)
      CALL wdbopn(MESSFL, fname, i, retcod)
   END IF

   IF (retcod == 0) THEN
      !     do opening message
      !     clear screen
      CALL scclal
      iopt = 1
      sclu = 201
      sgrp = 50
      CALL hdmesc(iopt, MESSFL, sclu, sgrp, filnam)
      !     open input file
      usrfl = 7
      acc = "SEQUENTIAL"
      frmt = "FORMATTED"
      rcl = 0
      stat = "OLD"
      CALL filopn(acc, frmt, rcl, stat, usrfl, filnam, retcod)
      IF (retcod == 0) THEN
         !        input file opened, process files block in input file
         !        initialize files to closed
         i = 14
         i0 = 0
         CALL zipi(i, i0, files)
         files(15) = MESSFL
         CALL filblk(usrfl, files, retcod)
         !        back to beginning of input file
         REWIND(usrfl)

         IF (retcod == 0) THEN
            !           file block processed without error - beginning message
            CALL scclal
            sgrp = 51
            iopt = 1
            CALL hdmest(iopt, MESSFL, sclu, sgrp)
            !           read users uci file
            messu = files(1)
            CALL uciinp(usrfl, MESSFL, messu)
            !           close users input file
            CLOSE(UNIT = usrfl)
            !           proceed to run model
            CALL hspf(files, retcod)
            !           simulation complete
            !           clear screen
            CALL scclal
            IF (retcod == 0) THEN
               sgrp = 52
               iopt = 1
               CALL hdmest(iopt, MESSFL, sclu, sgrp)
            ELSE IF (retcod == 1) THEN
               !              runfg=0 in global block - must stop
               sgrp = 53
               iopt = 1
               CALL hdmest(iopt, MESSFL, sclu, sgrp)
            ELSE IF (retcod == 2) THEN
               !              errors in input file -  must stop
               sgrp = 54
               iopt = 1
               CALL hdmest(iopt, MESSFL, sclu, sgrp)
            ELSE IF (retcod == 3) THEN
               !              no run keyword found in input file
               sgrp = 55
               iopt = 1
               CALL hdmest(iopt, MESSFL, sclu, sgrp)
            END IF
         ELSE
            !           error in files block
            sgrp = 56
            iopt = 1
            CALL hdmesi(iopt, MESSFL, sclu, sgrp, retcod)
         END IF
      ELSE
         !        error opening uci file
         sgrp = 57
         iopt = 1
         CALL hdmesi(iopt, MESSFL, sclu, sgrp, retcod)
      END IF

      !     close any dss files
      CALL dssclo
   END IF

END PROGRAM hspfbat
