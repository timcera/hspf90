SUBROUTINE wdbopn(wdmsfl, wdname, ronwfg, retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: int32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Open a WDM file.  File is opened as new or old, depending on
   !     the value of RONWFG.  The common block related to the WDM record
   !     buffer are initialized the first time this routine is called.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   CHARACTER(*), INTENT(IN) :: wdname
   INTEGER, INTENT(IN) :: ronwfg
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of the WDM file
   !     WDNAME - name of the WDM file
   !     RONWFG - read only/new file flag
   !              0- normal open of existing WDM file,
   !              1- open WDM file as read only (system dependent),
   !              2- open new WDM file
   !     RETCOD - return code
   !               0 - successful open
   !               1 - successful open, but invalid WDM file
   !              <0 - error on open, -IOSTAT, compiler specific

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: initfg, recrdl

   !  + + + LOCAL VARIABLES + + +
   INTEGER(kind=int32) :: ios

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA initfg/0/
   DATA recrdl/0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdbfin, wdcrea, wdflck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retcod = 0

   IF (recrdl == 0) THEN
      !       first time called, determine compiler flag specific
      !       definition of RECL units in OPEN

      !       create a small file and try to write different size strings
      OPEN(UNIT = wdmsfl, status="SCRATCH", access="DIRECT", form="UNFORMATTED", recl=4)
      WRITE(wdmsfl, rec=1, err=50) "1234567890123456"
      recrdl = 512
      GOTO 150
      50 WRITE(wdmsfl, rec=1, err=100) "12345678"
      recrdl = 1024
      GOTO 150
      100 WRITE(wdmsfl, rec=1, err=150) "1234"
      recrdl = 2048
      150 CLOSE(wdmsfl, status="DELETE")
   END IF

   IF (ronwfg == 1) THEN
      !       open file as 'read only'
      OPEN(UNIT = wdmsfl, file=wdname, status="OLD", access="DIRECT", form="UNFORMATTED", &
            & recl=recrdl, err=200, iostat=ios)
   ELSE IF (ronwfg == 2) THEN
      !       open new wdm file
      OPEN(UNIT = wdmsfl, file=wdname, status="NEW", access="DIRECT", form="UNFORMATTED", &
            & recl=recrdl, err=200, iostat=ios)
   ELSE
      !       open file w/out 'read only'
      OPEN(UNIT = wdmsfl, file=trim(wdname), status="OLD", access="DIRECT", form="UNFORMATTED", &
            & recl=recrdl, err=200, iostat=ios)
   END IF
   !     WDM file opened successfully
   IF (initfg == 0) THEN
      !       first time called, initialize WDM record buffer
      CALL wdbfin
      initfg = 1
   END IF
   !       new file, need to initialize it
   IF (ronwfg == 2) CALL wdcrea(wdmsfl)
   !       check WDM directory records
   IF (retcod == 0) CALL wdflck(wdmsfl, retcod)
   RETURN
   !       error on open, exact value of retcod may vary by system,
   !       set it to a negative value for consistancy
   200 retcod = ios
   IF (retcod > 0) retcod = -retcod
   IF (retcod == 0) retcod = -1
END SUBROUTINE wdbopn
