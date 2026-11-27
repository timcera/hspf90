SUBROUTINE log_msg(Msg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Msg
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: c
   CHARACTER(10) :: date, time, zone
   INTEGER, DIMENSION(8) :: dt
   CHARACTER(256), SAVE :: error_file_name
   LOGICAL :: exist_flag, open_flag
   INTEGER :: io_status
   CHARACTER(15) :: timex
   LOGICAL :: write_flag = .FALSE.
   !
   ! End of declarations
   !

   !DATA ERROR_FILE_NAME /'C:\TEMP\ERROR.FIL'/
   DATA error_file_name/"ERROR.FIL"/

   INQUIRE(FILE=error_file_name, EXIST=exist_flag, OPENED=open_flag, IOSTAT=io_status, ERR=100)

   !WRITE(*,*) OPEN_FLAG,EXIST_FLAG,IO_STATUS,TRIM(MSG)

   IF (trim(Msg) == "WRITE") write_flag = .TRUE.

   timex = ""
   CALL date_and_time(date, time, zone, dt)
   timex = time(1:2) // ":" // time(3:4) // ":" // time(5:10) // " : "

   IF (trim(Msg) == "OPEN" .OR. trim(Msg) == "WRITE") THEN
      IF (.NOT.open_flag) THEN
         IF (exist_flag) THEN
            !                   ACTION='DENYNONE', &
            OPEN(UNIT = 99, FILE=error_file_name, POSITION="APPEND", ERR=100, IOSTAT=io_status, &
                  & STATUS="OLD")
         ELSE
            !                   ACTION='DENYNONE', &
            OPEN(UNIT = 99, FILE=error_file_name, POSITION="APPEND", ERR=100, IOSTAT=io_status, &
                  & STATUS="NEW")
         END IF
         WRITE(99, *) timex // "LOG_MSG:ERROR.FIL OPENED"
      ELSE
         WRITE(99, *) timex // "LOG_MSG:ERROR.FIL ALREADY OPEN"
      END IF
   ELSE IF (trim(Msg) == "CLOSE") THEN
      IF (open_flag) THEN
         WRITE(99, *) timex // "LOG_MSG:ERROR.FIL CLOSING"
         CLOSE(99)
         open_flag = .FALSE.
      END IF
      write_flag = .FALSE.
   ELSE IF (open_flag .AND. write_flag) THEN
      WRITE(99, *) timex // trim(Msg)
      FLUSH(99)
   END IF

   RETURN

   100 WRITE(*, *) "Error ", mod(io_status, 16384), " opening ERROR.FIL", open_flag
   INQUIRE(99, ERR=200, IOSTAT=io_status, OPENED=open_flag)
   200 WRITE(*, *) "Status", mod(io_status, 16384), open_flag
   READ(*, *) c
   WRITE(*, *) c

END SUBROUTINE log_msg


SUBROUTINE f90_msg(Msg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Msg
   EXTERNAL log_msg
   !
   ! End of declarations
   !
   !        DLL_EXPORT F90_MSG

   CALL log_msg(Msg)

END SUBROUTINE f90_msg


!local
FUNCTION inquire_name(Name, Fun_def)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: inquire_name
   CHARACTER(256), INTENT(IN) :: Name
   INTEGER, INTENT(IN) :: Fun_def
   !
   ! Local variable declarations
   !
   INTEGER :: fun_base = 101
   INTEGER :: fun_opn, fun_try
   CHARACTER(512) :: msg
   LOGICAL :: open
   EXTERNAL log_msg
   !
   ! End of declarations
   !

   fun_opn = 0

   IF (Fun_def <= 0) THEN !try unit numbers starting here
      fun_try = fun_base
   ELSE !try beginning based on input arg
      fun_try = Fun_def
   END IF

   WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:BEG:", Fun_def, fun_try, fun_opn, fun_base, &
         & " " // trim(Name)
   CALL log_msg(msg)

   INQUIRE(FILE=Name, NUMBER=fun_opn, OPENED=open)

   WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:INX:", Fun_def, fun_try, fun_opn, open
   CALL log_msg(msg)

   IF (open .EQV. .FALSE.) THEN
      !unit not open
      IF (Fun_def >= 0) THEN !don't use old information from file unit table
         fun_opn = 0
      ELSE !use old unit number (vb6 code)
         WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:OLD:USE:", fun_opn
      END IF
   END IF

   DO WHILE (fun_opn == 0) !assign first available unit number to the file
      WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:INF:", Fun_def, fun_try, fun_opn, open
      CALL log_msg(msg)

      IF (open) THEN
         !open, try the next one
         WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:INQ:", Fun_def, fun_try, fun_opn, open
         CALL log_msg(msg)
         fun_try = fun_try + 1
      ELSE !this will be it
         WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:DON:", Fun_def, fun_try, fun_opn, open
         CALL log_msg(msg)
         fun_opn = fun_try
         IF (Fun_def < 0) THEN !don't reuse unit number (vb6 code)
            fun_base = fun_base + 1
            WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:FBS:", Fun_def, fun_opn, fun_base
         END IF
      END IF
   END DO

   WRITE(msg, *) "HASS_ENT:INQUIRE_NAME:ASN:", Fun_def, fun_try, fun_opn, open
   CALL log_msg(msg)

   inquire_name = fun_opn

END FUNCTION inquire_name


!general
SUBROUTINE f90_w99opn()
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL log_msg
   !
   ! End of declarations
   !
   !        dll_export F90_W99OPN
   CALL log_msg("WRITE")
END SUBROUTINE f90_w99opn


SUBROUTINE f90_w99clo()
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL log_msg
   !
   ! End of declarations
   !
   !        dll_export F90_W99CLO
   CALL log_msg("HASS_ENT:F90_W99CLO")
   CALL log_msg("CLOSE")
END SUBROUTINE f90_w99clo


FUNCTION f90_wdmopn(Unit, Name)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: f90_wdmopn
   INTEGER, INTENT(IN) :: Unit
   CHARACTER(*), INTENT(IN) :: Name
   !
   ! Local variable declarations
   !
   CHARACTER(256) :: msg
   LOGICAL :: open
   EXTERNAL log_msg
   !
   ! End of declarations
   !
   !        dll_export F90_WDMOPN

   INQUIRE(UNIT = Unit, OPENED=open)

   WRITE(msg, *) "HASS_ENT:F90_WDMOPN:", open, " ", trim(Name)
   CALL log_msg(msg)

   IF (open) THEN
      f90_wdmopn = 1
   ELSE
      OPEN(UNIT = Unit, FILE=Name, ACCESS="DIRECT", RECL=2048, STATUS="OLD", ERR=100)
      f90_wdmopn = 0
   END IF
   RETURN
   100 WRITE(*, *) "Error opening ", Unit, Name
   f90_wdmopn = -1

END FUNCTION f90_wdmopn


FUNCTION f90_wdmclo(Unit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: f90_wdmclo
   INTEGER :: Unit
   !
   ! Local variable declarations
   !
   INTEGER :: ios
   CHARACTER(256) :: msg
   EXTERNAL log_msg, wdflnu
   !
   ! End of declarations
   !
   !        dll_export F90_WDMCLO

   WRITE(msg, *) "HASS_ENT:F90_WDMCLO:UNIT", Unit
   CALL log_msg(msg)

   CLOSE(UNIT = Unit, ERR=100, IOSTAT=ios)

   WRITE(msg, *) "                    NO PROBLEM"
   CALL log_msg(msg)

   f90_wdmclo = 0
   !mark as unusable
   CALL wdflnu(Unit)
   RETURN

   100 WRITE(msg, *) "                    Error code ", mod(ios, 16384)
   CALL log_msg(msg)

   f90_wdmclo = -1

END FUNCTION f90_wdmclo


!adwdm:wdopxx
FUNCTION f90_wdbopn(Rwflg, Wdname) RESULT(wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: wdmsfl
   INTEGER, INTENT(IN) :: Rwflg
   CHARACTER(*), INTENT(IN) :: Wdname
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: inquire_name
   CHARACTER(256) :: lname
   CHARACTER(512) :: msg
   INTEGER :: retcod
   EXTERNAL get_wdm_fun, log_msg, wdbopn
   !
   ! End of declarations
   !
   !        dll_export F90_WDBOPN

   lname = Wdname
   IF (Rwflg == 1) THEN
      !read only, assign special number
      wdmsfl = inquire_name(lname, 100)
      WRITE(msg, *) "HASS_ENT:F90_WDBOPN:READONLY"
      CALL log_msg(msg)
   ELSE
      wdmsfl = inquire_name(lname, 0)
   END IF

   CALL get_wdm_fun(wdmsfl)

   WRITE(msg, *) "HASS_ENT:F90_WDBOPN:RWFLG,WDMSFL:", Rwflg, wdmsfl, " ", trim(lname)
   CALL log_msg(msg)

   CALL wdbopn(wdmsfl, lname, Rwflg, retcod)

   IF (retcod/=0) THEN
      IF (retcod < -10) retcod = abs(retcod) - 16384
      !WRITE(*,*) 'HASS_ENT:F90_WDBOPN: "'//LNAME,'" retc:',RETCOD
      wdmsfl = 0
   END IF

   WRITE(msg, *) "HASS_ENT:F90_WDBOPN:RETCOD,WDMSFL:", retcod, wdmsfl
   CALL log_msg(msg)

END FUNCTION f90_wdbopn


!adwdm:wdopxx
SUBROUTINE f90_wdbopnr(Rwflg, Wdname, Wdmsfl, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Rwflg
   CHARACTER(*), INTENT(IN) :: Wdname
   INTEGER, INTENT(OUT) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: inquire_name
   CHARACTER(256) :: lname
   CHARACTER(512) :: msg
   EXTERNAL log_msg, wdbopn
   !
   ! End of declarations
   !
   !        dll_export F90_WDBOPNR

   lname = Wdname
   !WDMSFL= INQUIRE_NAME(LNAME,WDMSFL)

   IF (Rwflg == 1) THEN
      !special case for hspfmsg.wdm (or any other readonly file)
      Wdmsfl = 100
   ELSE
      Wdmsfl = inquire_name(lname, Wdmsfl)
   END IF
   !CALL GET_WDM_FUN(WDMSFL)

   WRITE(msg, *) "HASS_ENT:F90_WDBOPNR:entr:WDMSFL,RWFLG:", Wdmsfl, Rwflg, " ", trim(lname)
   CALL log_msg(msg)

   !IF (WDMSFL .LT. 0) THEN
   !  WDMSFL = -WDMSFL
   !END IF

   CALL wdbopn(Wdmsfl, lname, Rwflg, Retcod)

   IF (Retcod/=0) THEN
      IF (Retcod < -10) Retcod = abs(Retcod) - 16384
      Wdmsfl = 0
   END IF

   WRITE(msg, *) "HASS_ENT:F90_WDBOPNR:exit:WDMSFL,RETCOD", Wdmsfl, Retcod
   CALL log_msg(msg)

END SUBROUTINE f90_wdbopnr


!local
SUBROUTINE get_wdm_fun(Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Wdmsfl
   !
   ! Local variable declarations
   !
   CHARACTER(256) :: msg
   INTEGER :: nxtwdm
   LOGICAL :: opfg
   EXTERNAL log_msg
   !
   ! End of declarations
   !

   WRITE(msg, *) "HASS_ENT:GET_WDM_FUN:entry:WDMSFL:", Wdmsfl
   CALL log_msg(msg)

   IF (Wdmsfl >= 100) THEN
      nxtwdm = Wdmsfl
   ELSE
      nxtwdm = 101
   END IF

   Wdmsfl = 0
   DO WHILE (Wdmsfl == 0)
      INQUIRE(UNIT = nxtwdm, OPENED=opfg)
      IF (opfg) THEN
         nxtwdm = nxtwdm + 1
      ELSE
         Wdmsfl = nxtwdm
      END IF
   END DO

   WRITE(msg, *) "HASS_ENT:GET_WDM_FUN:exit :WDMSFL:", Wdmsfl
   CALL log_msg(msg)

END SUBROUTINE get_wdm_fun


!adwdm:utwdmd
FUNCTION f90_wdflcl(Wdmsfl) RESULT(retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: retcod
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   CHARACTER(200) :: fnam
   INTEGER :: fun
   CHARACTER(256) :: msg
   LOGICAL :: open
   EXTERNAL log_msg, wdflcl
   !
   ! End of declarations
   !
   !        dll_export F90_WDFLCL

   WRITE(msg, *) "HASS_ENT:F90_WDFLCL:entry:WDMSFL:", Wdmsfl
   CALL log_msg(msg)

   INQUIRE(UNIT = Wdmsfl, OPENED=open, NAME=fnam)

   IF (open) THEN
      CALL wdflcl(Wdmsfl, retcod)
      WRITE(msg, *) "HASS_ENT:F90_WDFLCL:close:WDMSFL:RETCOD:", Wdmsfl, retcod
      CALL log_msg(msg)

      INQUIRE(UNIT = Wdmsfl, OPENED=open)
      WRITE(msg, *) "HASS_ENT:F90_WDFLCL:opned:WDMSFL:", Wdmsfl, open
      CALL log_msg(msg)
      INQUIRE(FILE=fnam, NUMBER=fun, OPENED=open)
      WRITE(msg, *) "HASS_ENT:F90_WDFLCL:final:WDMSFL:", fun, open, " ", trim(fnam)
      CALL log_msg(msg)
   ELSE
      !not open, cant close it
      WRITE(msg, *) "HASS_ENT:F90_WDFLCL:not open"
      CALL log_msg(msg)
      retcod = -255
   END IF
END FUNCTION f90_wdflcl


FUNCTION f90_inqnam(Nam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: f90_inqnam
   CHARACTER(*), INTENT(IN) :: Nam
   !
   ! Local variable declarations
   !
   INTEGER :: fun = 0
   CHARACTER(200) :: lnam
   CHARACTER(256) :: msg
   LOGICAL :: open
   EXTERNAL log_msg
   !
   ! End of declarations
   !
   !check to see if a file name is open
   !        dll_export F90_INQNAM

   WRITE(lnam, *) Nam
   INQUIRE(FILE=lnam, NUMBER=fun, OPENED=open)

   WRITE(msg, *) "HASS_ENT:F90_INQNAM:", fun, open, " ", trim(lnam)
   CALL log_msg(msg)

   IF (open) THEN
      f90_inqnam = fun
   ELSE
      f90_inqnam = 0
   END IF

END FUNCTION f90_inqnam


!util:utchar
SUBROUTINE f90_datlst_xx(Date, Idstr, Len, Errcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Date
   INTEGER, INTENT(OUT), DIMENSION(21) :: Idstr
   INTEGER, INTENT(OUT) :: Len
   INTEGER, INTENT(OUT) :: Errcod
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(21) :: dstrng
   INTEGER :: i, j
   EXTERNAL datlst
   !
   ! End of declarations
   !
   !        dll_export F90_DATLST_XX

   CALL datlst(Date, dstrng, Len, Errcod)
   j = 0
   i = 0
   Loop_1_1: DO
      j = j + 1
      i = i + 1
      IF (i == 10) THEN
         IF (dstrng(i + 1) == " ") THEN
            Idstr(j) = 32 ! single digit day, move right
            j = j + 1
            Len = Len + 1
         END IF
      END IF
      IF (j > Len) EXIT Loop_1_1
      Idstr(j) = ichar(dstrng(i))
   END DO Loop_1_1

END SUBROUTINE f90_datlst_xx


!util:utchar
SUBROUTINE f90_decchx_xx(Reain, Len, Sigdig, Decpla, Istr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Reain
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Sigdig
   INTEGER, INTENT(IN) :: Decpla
   INTEGER, INTENT(OUT), DIMENSION(*) :: Istr
   !
   ! Local variable declarations
   !
   INTEGER :: i
   CHARACTER(1), DIMENSION(20) :: str
   EXTERNAL decchx
   !
   ! End of declarations
   !
   !        dll_export F90_DECCHX_XX

   CALL decchx(Reain, Len, Sigdig, Decpla, str)
   DO i = 1, Len
      Istr(i) = ichar(str(i))
   END DO

END SUBROUTINE f90_decchx_xx


!util:utdate
SUBROUTINE f90_cmptim(Tcode1, Tstep1, Tcode2, Tstep2, Tstepf, Tcdcmp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tcode1
   INTEGER, INTENT(IN) :: Tstep1
   INTEGER, INTENT(IN) :: Tcode2
   INTEGER, INTENT(IN) :: Tstep2
   INTEGER, INTENT(OUT) :: Tstepf
   INTEGER, INTENT(OUT) :: Tcdcmp
   EXTERNAL cmptim
   !
   ! End of declarations
   !
   !        dll_export F90_CMPTIM

   CALL cmptim(Tcode1, Tstep1, Tcode2, Tstep2, Tstepf, Tcdcmp)

END SUBROUTINE f90_cmptim


!util:utdate
SUBROUTINE f90_datnxt(Intrvl, Upback, Datex)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Intrvl
   INTEGER, INTENT(IN) :: Upback
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Datex
   EXTERNAL datnxt
   !
   ! End of declarations
   !
   !        dll_export F90_DATNXT

   CALL datnxt(Intrvl, Upback, Datex)

END SUBROUTINE f90_datnxt


!util:utdate
FUNCTION f90_daymon(Yr, Mo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: f90_daymon
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Mo
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: daymon
   !
   ! End of declarations
   !
   !        dll_export F90_DAYMON

   f90_daymon = daymon(Yr, Mo)

END FUNCTION f90_daymon


!util:utdate
SUBROUTINE f90_timadd(Date1, Tcode, Tstep, Nvals, Date2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(OUT), DIMENSION(6) :: Date2
   EXTERNAL timadd
   !
   ! End of declarations
   !
   !        dll_export F90_TIMADD

   CALL timadd(Date1, Tcode, Tstep, Nvals, Date2)

END SUBROUTINE f90_timadd


!util:utdate
SUBROUTINE f90_timdif(Date1, Date2, Tcode, Tstep, Nvals)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN), DIMENSION(6) :: Date2
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(OUT) :: Nvals
   EXTERNAL timdif
   !
   ! End of declarations
   !
   !        dll_export F90_TIMDIF

   CALL timdif(Date1, Date2, Tcode, Tstep, Nvals)

END SUBROUTINE f90_timdif


!util:utdate
SUBROUTINE f90_timcnv(Date1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date1
   EXTERNAL timcnv
   !
   ! End of declarations
   !
   !        dll_export F90_TIMCNV

   CALL timcnv(Date1)

END SUBROUTINE f90_timcnv


!util:utdate
SUBROUTINE f90_timcvt(Date1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date1
   EXTERNAL timcvt
   !
   ! End of declarations
   !
   !        dll_export F90_TIMCVT

   CALL timcvt(Date1)

END SUBROUTINE f90_timcvt


!util:utdate
SUBROUTINE f90_timbak(Tcode, Date1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date1
   EXTERNAL timbak
   !
   ! End of declarations
   !
   !        dll_export F90_TIMBAK

   CALL timbak(Tcode, Date1)

END SUBROUTINE f90_timbak


!util:utdate
FUNCTION f90_timchk(Date1, Date2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: f90_timchk
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN), DIMENSION(6) :: Date2
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: timchk
   !
   ! End of declarations
   !
   !        dll_export F90_TIMCHK

   f90_timchk = timchk(Date1, Date2)

END FUNCTION f90_timchk


!util:utdate
SUBROUTINE f90_jdmody(Year, Jday, Mon, Day)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Year
   INTEGER, INTENT(IN) :: Jday
   INTEGER, INTENT(OUT) :: Mon
   INTEGER, INTENT(OUT) :: Day
   EXTERNAL jdmody
   !
   ! End of declarations
   !
   !        dll_export F90_JDMODY

   CALL jdmody(Year, Jday, Mon, Day)

END SUBROUTINE f90_jdmody


!util:utdate
SUBROUTINE f90_dtmcmn(Ndat, Strt, Stop, Tstep, Tcode, Sdat, Edat, Ts, Tc, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndat
   INTEGER, INTENT(IN), DIMENSION(6, Ndat) :: Strt
   INTEGER, INTENT(IN), DIMENSION(6, Ndat) :: Stop
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdat
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edat
   INTEGER, INTENT(OUT) :: Ts
   INTEGER, INTENT(OUT) :: Tc
   INTEGER, INTENT(OUT) :: Retcod
   EXTERNAL dtmcmn
   !
   ! End of declarations
   !
   !        dll_export F90_DTMCMN

   CALL dtmcmn(Ndat, Strt, Stop, Tstep, Tcode, Sdat, Edat, Ts, Tc, Retcod)
END SUBROUTINE f90_dtmcmn


!util:utnumb
SUBROUTINE f90_decprc(Sigdig, Decpla, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Sigdig
   INTEGER, INTENT(IN) :: Decpla
   REAL, INTENT(INOUT) :: Rval
   EXTERNAL decprc
   !
   ! End of declarations
   !
   !        dll_export F90_DECPRC

   CALL decprc(Sigdig, Decpla, Rval)
END SUBROUTINE f90_decprc


!adwdm:utwdmd
SUBROUTINE f90_wdbfin()
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL wdbfin
   !
   ! End of declarations
   !
   !        dll_export F90_WDBFIN

   CALL wdbfin
END SUBROUTINE f90_wdbfin


!adwdm:utwdmd
SUBROUTINE f90_wddsnx(Wdmsfl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   EXTERNAL wddsnx
   !
   ! End of declarations
   !
   !        dll_export F90_WDDSNX

   CALL wddsnx(Wdmsfl, Dsn)
END SUBROUTINE f90_wddsnx


!adwdm:utdwmd
FUNCTION f90_wdckdt(Wdmsfl, Dsn) RESULT(dstyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: dstyp
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: wdckdt
   !
   ! End of declarations
   !
   !        dll_export F90_WDCKDT
   !CHARACTER*256      :: MSG

   dstyp = wdckdt(Wdmsfl, Dsn)

   !WRITE(MSG,*) 'WDCKDT:',WDMSFL,DSN,DSTYP
   !CALL LOG_MSG(MSG)

END FUNCTION f90_wdckdt


!adwdm:ztwdmf
SUBROUTINE f90_wmsgtx_xx(Messfl, Sclu, Sgrp, Lnflds, Lscol, Lflen, Ilftyp, Lapos, Limin, Limax, &
      & Lidef, Lrmin, Lrmax, Lrdef, Lnmhdr, Ihdrbuf, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(OUT) :: Lnflds
   INTEGER, INTENT(OUT), DIMENSION(30) :: Lscol
   INTEGER, INTENT(OUT), DIMENSION(30) :: Lflen
   INTEGER, INTENT(OUT), DIMENSION(30) :: Ilftyp
   INTEGER, INTENT(OUT), DIMENSION(30) :: Lapos
   INTEGER, INTENT(OUT), DIMENSION(30) :: Limin
   INTEGER, INTENT(OUT), DIMENSION(30) :: Limax
   INTEGER, INTENT(OUT), DIMENSION(30) :: Lidef
   REAL, INTENT(OUT), DIMENSION(30) :: Lrmin
   REAL, INTENT(OUT), DIMENSION(30) :: Lrmax
   REAL, INTENT(OUT), DIMENSION(30) :: Lrdef
   INTEGER, INTENT(OUT) :: Lnmhdr
   INTEGER, INTENT(OUT), DIMENSION(78, 5) :: Ihdrbuf
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(78, 5) :: hdrbuf
   INTEGER :: i, j
   CHARACTER(1), DIMENSION(30) :: lftyp
   EXTERNAL wmsgtx
   !
   ! End of declarations
   !
   !       Get selected information about a table 2d parm screen

   !        dll_export F90_WMSGTX_XX

   !write(*,*) 'hass_ent:f90_wmsgtx_xx:',messfl,sclu,sgrp
   CALL wmsgtx(Messfl, Sclu, Sgrp, Lnflds, Lscol, Lflen, lftyp, Lapos, Limin, Limax, Lidef, Lrmin, &
         & Lrmax, Lrdef, Lnmhdr, hdrbuf, Retcod)
   !write(*,*) 'hass_ent:f90_wmsgtx_xx:',retcod

   DO i = 1, 30
      Ilftyp(i) = ichar(lftyp(i))
   END DO
   DO i = 1, 5
      DO j = 1, 78
         Ihdrbuf(j, i) = ichar(hdrbuf(j, i))
      END DO
   END DO

END SUBROUTINE f90_wmsgtx_xx


!wdm:ztwdmf
SUBROUTINE f90_wmsgtt_xx(Wdmsfl, Dsn, Gnum, Initfg, Olen, Cont, Lobuff)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Gnum
   INTEGER, INTENT(IN) :: Initfg
   INTEGER, INTENT(INOUT) :: Olen
   INTEGER, INTENT(OUT) :: Cont
   INTEGER, INTENT(OUT), DIMENSION(256) :: Lobuff
   !
   ! Local variable declarations
   !
   INTEGER :: i
   CHARACTER(1), DIMENSION(256) :: obuff
   EXTERNAL wmsgtt
   !
   ! End of declarations
   !
   !        dll_export F90_WMSGTT_XX

   IF (Olen > 256) Olen = 256

   CALL wmsgtt(Wdmsfl, Dsn, Gnum, Initfg, Olen, obuff, Cont)

   DO i = 1, Olen
      Lobuff(i) = ichar(obuff(i))
   END DO

END SUBROUTINE f90_wmsgtt_xx


!wdm:wdtms1
SUBROUTINE f90_wdtget(Wdmsfl, Dsn, Delt, Dates, Nval, Dtran, Qualfg, Tunits, Rval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Delt
   INTEGER, DIMENSION(6) :: Dates
   INTEGER :: Dtran
   INTEGER :: Qualfg
   INTEGER :: Tunits
   REAL, DIMENSION(Nval) :: Rval
   INTEGER :: Retcod
   EXTERNAL wdtget
   !
   ! End of declarations
   !
   !        dll_export F90_WDTGET

   CALL wdtget(Wdmsfl, Dsn, Delt, Dates, Nval, Dtran, Qualfg, Tunits, Rval, Retcod)
END SUBROUTINE f90_wdtget


!wdm:wdtms1
SUBROUTINE f90_wdtput(Wdmsfl, Dsn, Delt, Dates, Nval, Dtovwr, Qualfg, Tunits, Rval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Delt
   INTEGER, DIMENSION(6) :: Dates
   INTEGER :: Dtovwr
   INTEGER :: Qualfg
   INTEGER :: Tunits
   REAL, DIMENSION(Nval) :: Rval
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(256) :: msg
   EXTERNAL log_msg, wdtput
   !
   ! End of declarations
   !
   !        dll_export F90_WDTPUT

   WRITE(msg, *) "F90_WDTPUT:call:", Wdmsfl, Dsn, Delt, Dates, Nval, Dtovwr, Qualfg, Tunits
   CALL log_msg(msg)
   CALL wdtput(Wdmsfl, Dsn, Delt, Dates, Nval, Dtovwr, Qualfg, Tunits, Rval, Retcod)
   WRITE(msg, *) "F90_WDTPUT:exit:", Retcod
   CALL log_msg(msg)

END SUBROUTINE f90_wdtput


!wdm:wdtms2
SUBROUTINE f90_wtfndt(Wdmsfl, Dsn, Gpflg, Tdsfrc, Sdat, Edat, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Gpflg
   INTEGER :: Tdsfrc
   INTEGER, DIMENSION(6) :: Sdat
   INTEGER, DIMENSION(6) :: Edat
   INTEGER :: Retcod
   EXTERNAL wtfndt
   !
   ! End of declarations
   !
   !        dll_export F90_WTFNDT

   !WRITE(*,*) 'HASS_ENT:F90_WTFNDT:',WDMSFL,DSN,GPFLG
   CALL wtfndt(Wdmsfl, Dsn, Gpflg, Tdsfrc, Sdat, Edat, Retcod)
   !WRITE(*,*) 'HASS_ENT:F90_WTFNDT:',RETCOD,TDSFRC
END SUBROUTINE f90_wtfndt


!wdm:wdbtch
SUBROUTINE f90_wdbsgc_xx(Wdmsfl, Dsn, Saind, Salen, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Saind
   INTEGER :: Salen
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ival
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(80) :: csaval
   INTEGER :: i, retcod
   EXTERNAL wdbsgc
   !
   ! End of declarations
   !
   !        dll_export F90_WDBSGC_XX

   CALL wdbsgc(Wdmsfl, Dsn, Saind, Salen, csaval, retcod)
   IF (retcod == 0) THEN
      DO i = 1, Salen
         Ival(i) = ichar(csaval(i))
      END DO
   ELSE
      DO i = 1, Salen
         Ival(i) = 32
      END DO
   END IF
END SUBROUTINE f90_wdbsgc_xx


!wdm:wdbtch
SUBROUTINE f90_wdlbad(Wdmsfl, Dsn, Dstype, Psa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Dstype
   INTEGER :: Psa
   EXTERNAL wdlbad
   !
   ! End of declarations
   !
   !        dll_export F90_WDLBAD

   CALL wdlbad(Wdmsfl, Dsn, Dstype, Psa)

END SUBROUTINE f90_wdlbad


!wdm:wdbtch
SUBROUTINE f90_wdbsgi(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Salen
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Saind
   INTEGER, DIMENSION(Salen) :: Saval
   INTEGER :: Retcod
   EXTERNAL wdbsgi
   !
   ! End of declarations
   !
   !        dll_export F90_WDBSGI

   CALL wdbsgi(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)

END SUBROUTINE f90_wdbsgi


!wdm:wdbtch
SUBROUTINE f90_wdbsgr(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Salen
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Saind
   REAL, DIMENSION(Salen) :: Saval
   INTEGER :: Retcod
   EXTERNAL wdbsgr
   !
   ! End of declarations
   !
   !        dll_export F90_WDBSGR

   CALL wdbsgr(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)

END SUBROUTINE f90_wdbsgr


!wdm:wdbtch
SUBROUTINE f90_wddsrn(Wdmsfl, Odsn, Ndsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Odsn
   INTEGER :: Ndsn
   INTEGER :: Retcod
   EXTERNAL wddsrn
   !
   ! End of declarations
   !
   !        dll_export F90_WDDSRN

   CALL wddsrn(Wdmsfl, Odsn, Ndsn, Retcod)

END SUBROUTINE f90_wddsrn


!wdm:wdatrb
SUBROUTINE f90_wdbsac(Wdmsfl, Dsn, Messfl, Saind, Salen, Retcod, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Messfl
   INTEGER :: Saind
   INTEGER :: Salen
   INTEGER :: Retcod
   CHARACTER(*), INTENT(IN) :: Cval
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(80) :: cval1
   CHARACTER(80) :: cval80
   EXTERNAL cvarar, wdbsac
   !
   ! End of declarations
   !
   !        dll_export F90_WDBSAC

   cval80 = Cval
   CALL cvarar(Salen, cval80, Salen, cval1)

   CALL wdbsac(Wdmsfl, Dsn, Messfl, Saind, Salen, cval1, Retcod)

END SUBROUTINE f90_wdbsac


!wdm:wdatrb
SUBROUTINE f90_wdbsai(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Salen
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Messfl
   INTEGER :: Saind
   INTEGER, DIMENSION(Salen) :: Saval
   INTEGER :: Retcod
   EXTERNAL wdbsai
   !
   ! End of declarations
   !
   !        dll_export F90_WDBSAI

   CALL wdbsai(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)

END SUBROUTINE f90_wdbsai


!wdm:wdatrb
SUBROUTINE f90_wdbsar(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Salen
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Messfl
   INTEGER :: Saind
   REAL, DIMENSION(Salen) :: Saval
   INTEGER :: Retcod
   EXTERNAL wdbsar
   !
   ! End of declarations
   !
   !        dll_export F90_WDBSAR

   CALL wdbsar(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)

END SUBROUTINE f90_wdbsar


!wdm:wddlg
SUBROUTINE f90_wdlget(Wdmsfl, Dsn, Itype, Att1, Att2, Len, Id, Olen, Dlgbuf, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Len
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Itype
   INTEGER :: Att1
   INTEGER :: Att2
   INTEGER :: Id
   INTEGER :: Olen
   REAL, DIMENSION(Len) :: Dlgbuf
   INTEGER :: Retcod
   EXTERNAL wdlget
   !
   ! End of declarations
   !
   !        dll_export F90_WDLGET

   CALL wdlget(Wdmsfl, Dsn, Itype, Att1, Att2, Len, Id, Olen, Dlgbuf, Retcod)
END SUBROUTINE f90_wdlget


!wdm:wddlg
SUBROUTINE f90_wdllsu(Wdmsfl, Dsn, Ilen, Olen, Type, Att1, Att2, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ilen
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Olen
   INTEGER, DIMENSION(Ilen) :: Type
   INTEGER, DIMENSION(Ilen) :: Att1
   INTEGER, DIMENSION(Ilen) :: Att2
   INTEGER :: Retcod
   EXTERNAL wdllsu
   !
   ! End of declarations
   !
   !        dll_export F90_WDLLSU

   CALL wdllsu(Wdmsfl, Dsn, Ilen, Olen, Type, Att1, Att2, Retcod)
END SUBROUTINE f90_wdllsu


!wdm:wdmid
SUBROUTINE f90_wdiini
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL log_msg, wdiini
   !
   ! End of declarations
   !

   !        dll_export F90_WDIINI

   CALL log_msg("HASS_ENT:F90_WDIINI")
   CALL wdiini

END SUBROUTINE f90_wdiini


!wdm:wdmid
SUBROUTINE f90_widadd(Wdmsfl, Mxintv, Wdid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Mxintv
   CHARACTER(*), INTENT(IN) :: Wdid
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: lwdid
   EXTERNAL widadd
   !
   ! End of declarations
   !

   !        dll_export F90_WIDADD

   lwdid = Wdid
   CALL widadd(Wdmsfl, Mxintv, lwdid)

END SUBROUTINE f90_widadd


!graph:grutil
SUBROUTINE f90_scalit(Itype, Mmin, Mmax, Plmn, Plmx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Itype
   REAL :: Mmin
   REAL :: Mmax
   REAL, INTENT(INOUT) :: Plmn
   REAL :: Plmx
   EXTERNAL scalit
   !
   ! End of declarations
   !
   !        dll_export F90_SCALIT

   CALL scalit(Itype, Mmin, Mmax, Plmn, Plmx)
   IF (Itype == 2 .AND. Plmn < 1.0) Plmn = 1.0

END SUBROUTINE f90_scalit


!newaqt:utdir
SUBROUTINE f90_tsdrre(Wdmsfl, Datopt, Dostus)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Datopt
   INTEGER, INTENT(IN) :: Dostus
   !
   ! Local variable declarations
   !
   INTEGER :: i0, iopt
   EXTERNAL hdmes3, tsdrre
   !
   ! End of declarations
   !
   !        dll_export F90_TSDRRE

   iopt = 10
   i0 = 0
   IF (Dostus == 0) THEN
      CALL hdmes3(iopt, "GenScnInitialize")
   ELSE IF (Dostus == 1) THEN
      CALL hdmes3(iopt, "WDM Initialize")
   END IF
   iopt = 1
   CALL hdmes3(iopt, "Reading WDM Dataset Information")

   CALL tsdrre(Wdmsfl, Datopt, i0)

   iopt = 99
   IF (Dostus == 0) THEN
      CALL hdmes3(iopt, "GenScnInitialize Complete")
   ELSE IF (Dostus == 1) THEN
      CALL hdmes3(iopt, "WDM Initialize Complete")
   END IF

END SUBROUTINE f90_tsdrre


!newaqt:utdir
SUBROUTINE f90_tsdsin(Wdmsfl, Ucipth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   CHARACTER(*), INTENT(IN) :: Ucipth
   !
   ! Local variable declarations
   !
   CHARACTER(8), DIMENSION(200) :: clocid
   INTEGER :: dostus, mxloc, nloc
   REAL, DIMENSION(200) :: lat, lng
   INTEGER, DIMENSION(200) :: lcid, mkstat
   CHARACTER(40), DIMENSION(200) :: lcname
   CHARACTER(64) :: lucipth
   CHARACTER(256) :: msg
   EXTERNAL log_msg, tsdsvl
   !
   ! End of declarations
   !
   !        dll_export F90_TSDSIN

   lucipth = Ucipth
   mxloc = 200
   dostus = 0

   WRITE(msg, *) "F90_tsdsvl_xx:ucipth: ", Ucipth
   CALL log_msg(msg)

   CALL tsdsvl(Wdmsfl, mxloc, dostus, lucipth, nloc, lat, lng, mkstat, lcid, lcname, clocid)

END SUBROUTINE f90_tsdsin


!newaqt:utdir
SUBROUTINE f90_tsdspc_xx(Dsn, Isennm, Irchnm, Iconnm, Tu, Ts, Sdate, Edate, Grpsiz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsn
   INTEGER, INTENT(OUT), DIMENSION(8) :: Isennm
   INTEGER, INTENT(OUT), DIMENSION(8) :: Irchnm
   INTEGER, INTENT(OUT), DIMENSION(8) :: Iconnm
   INTEGER :: Tu
   INTEGER :: Ts
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   INTEGER :: Grpsiz
   !
   ! Local variable declarations
   !
   INTEGER :: l
   CHARACTER(8) :: lconnm, lrchnm, lsennm
   CHARACTER(256) :: msg
   EXTERNAL log_msg, tsdspc
   !
   ! End of declarations
   !
   !        dll_export F90_TSDSPC_XX

   CALL tsdspc(Dsn, lsennm, lrchnm, lconnm, Tu, Ts, Sdate, Edate, Grpsiz)

   WRITE(msg, *) "F90_TSDSPC_XX:", Dsn, lsennm, lrchnm, lconnm, Tu, Ts
   CALL log_msg(msg)

   DO l = 1, 8
      Isennm(l) = ichar(lsennm(l:l))
      Irchnm(l) = ichar(lrchnm(l:l))
      Iconnm(l) = ichar(lconnm(l:l))
   END DO

END SUBROUTINE f90_tsdspc_xx


!newaqt:utdir
SUBROUTINE f90_tsdsct(Lntloc, Lntsen, Lntcon, Lntdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Lntloc
   INTEGER :: Lntsen
   INTEGER :: Lntcon
   INTEGER :: Lntdsn
   EXTERNAL tsdsct
   !
   ! End of declarations
   !
   !        dll_export F90_TSDSCT

   CALL tsdsct(Lntloc, Lntsen, Lntcon, Lntdsn)

END SUBROUTINE f90_tsdsct


!newaqt:utdir
SUBROUTINE f90_tsdsun_xx(Lntloc, Lntsen, Lntcon, Iunloc, Iunsen, Iuncon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lntloc
   INTEGER, INTENT(IN) :: Lntsen
   INTEGER, INTENT(IN) :: Lntcon
   INTEGER, INTENT(OUT), DIMENSION(8, Lntloc) :: Iunloc
   INTEGER, INTENT(OUT), DIMENSION(8, Lntsen) :: Iunsen
   INTEGER, INTENT(OUT), DIMENSION(8, Lntcon) :: Iuncon
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ctmp
   INTEGER :: i, l
   CHARACTER(8), ALLOCATABLE, DIMENSION(:) :: luncon, lunloc, lunsen
   EXTERNAL tsdsun
   !
   ! End of declarations
   !
   !        dll_export F90_TSDSUN_XX

   ALLOCATE(lunloc(Lntloc))
   ALLOCATE(lunsen(Lntsen))
   ALLOCATE(luncon(Lntcon))

   CALL tsdsun(lunloc, lunsen, luncon)

   DO i = 1, Lntloc
      DO l = 1, 8
         ctmp = lunloc(i)
         Iunloc(l, i) = ichar(ctmp(l:l))
      END DO
   END DO

   DO i = 1, Lntsen
      DO l = 1, 8
         ctmp = lunsen(i)
         Iunsen(l, i) = ichar(ctmp(l:l))
      END DO
   END DO

   DO i = 1, Lntcon
      DO l = 1, 8
         ctmp = luncon(i)
         Iuncon(l, i) = ichar(ctmp(l:l))
      END DO
   END DO

   DEALLOCATE(lunloc, lunsen, luncon)

END SUBROUTINE f90_tsdsun_xx


!newaqt:utdir
SUBROUTINE f90_tsespc(Spsen, Sploc, Spcon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Spsen
   CHARACTER(*), INTENT(IN) :: Sploc
   CHARACTER(*), INTENT(IN) :: Spcon
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: lcon, lloc, lsen
   EXTERNAL tsespc
   !
   ! End of declarations
   !
   !        dll_export F90_TSESPC

   lsen = Spsen
   lloc = Sploc
   lcon = Spcon
   CALL tsespc(lsen, lloc, lcon)
END SUBROUTINE f90_tsespc


!newaqt:utdir
SUBROUTINE f90_tsaput(Dsn, Spsen, Sploc, Spcon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsn
   CHARACTER(*), INTENT(IN) :: Spsen
   CHARACTER(*), INTENT(IN) :: Sploc
   CHARACTER(*), INTENT(IN) :: Spcon
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: lcon, lloc, lsen
   EXTERNAL tsaput
   !
   ! End of declarations
   !
   !        dll_export F90_TSAPUT

   lsen = Spsen
   lloc = Sploc
   lcon = Spcon
   CALL tsaput(Dsn, lsen, lloc, lcon)
END SUBROUTINE f90_tsaput


!newaqt:utdir
SUBROUTINE f90_tsdsm(Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsn
   EXTERNAL tsdsm
   !
   ! End of declarations
   !
   !        dll_export F90_TSDSM

   CALL tsdsm(Dsn)
END SUBROUTINE f90_tsdsm


!newaqt:tsplot
SUBROUTINE f90_cmstrm(Start, Enddt, Nstrm, Lstrm, Fstrm, Bufmax, Yx, Ts, Tu, Nvals, Indx, Cstrm, &
      & Ststrm, Enstrm, Trstrm, Strmpk, Avstvl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nstrm
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN), DIMENSION(6) :: Start
   INTEGER, INTENT(IN), DIMENSION(6) :: Enddt
   INTEGER, INTENT(IN) :: Lstrm
   REAL, INTENT(IN) :: Fstrm
   REAL, INTENT(IN), DIMENSION(Bufmax) :: Yx
   REAL :: Ts
   REAL :: Tu
   INTEGER :: Nvals
   INTEGER, INTENT(INOUT), DIMENSION(Bufmax) :: Indx
   INTEGER, INTENT(IN) :: Cstrm
   INTEGER, INTENT(IN), DIMENSION(6, Nstrm) :: Ststrm
   INTEGER, INTENT(IN), DIMENSION(6, Nstrm) :: Enstrm
   REAL, INTENT(OUT), DIMENSION(Nstrm) :: Trstrm
   REAL, INTENT(OUT), DIMENSION(Nstrm) :: Strmpk
   REAL, INTENT(OUT), DIMENSION(Nstrm) :: Avstvl
   EXTERNAL cmstrm
   !
   ! End of declarations
   !
   !        dll_export F90_CMSTRM

   CALL cmstrm(Start, Enddt, Nstrm, Lstrm, Fstrm, Bufmax, Yx, Ts, Tu, Nvals, Indx, Cstrm, Ststrm, &
         & Enstrm, Trstrm, Strmpk, Avstvl)

END SUBROUTINE f90_cmstrm


!newaqt:tsplot
SUBROUTINE f90_fitlin(Npts, Bufmax, Yx, Acoef, Bcoef, Rsquar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Npts
   REAL, INTENT(IN), DIMENSION(Bufmax) :: Yx
   REAL, INTENT(OUT) :: Acoef
   REAL, INTENT(OUT) :: Bcoef
   REAL, INTENT(OUT) :: Rsquar
   EXTERNAL fitlin
   !
   ! End of declarations
   !
   !        dll_export F90_FITLIN

   CALL fitlin(Npts, Bufmax, Yx, Acoef, Bcoef, Rsquar)

END SUBROUTINE f90_fitlin


!newaqt:tsplot
SUBROUTINE f90_sglabl_xx(Ndsn, Isennm, Ilocnm, Iconnm, Tu, Dtran, Which, Typind, Cntcon, Cntsen, &
      & Cntloc, Ialab, Iyrlab, Iyllab, Ititl, Ilab, Itran, Itunit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(IN), DIMENSION(*) :: Isennm
   INTEGER, INTENT(IN), DIMENSION(*) :: Ilocnm
   INTEGER, INTENT(IN), DIMENSION(*) :: Iconnm
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(INOUT), DIMENSION(Ndsn) :: Which
   INTEGER, INTENT(INOUT), DIMENSION(Ndsn) :: Typind
   INTEGER, INTENT(OUT) :: Cntcon
   INTEGER, INTENT(OUT) :: Cntsen
   INTEGER, INTENT(OUT) :: Cntloc
   INTEGER, INTENT(OUT), DIMENSION(80) :: Ialab
   INTEGER, INTENT(OUT), DIMENSION(80) :: Iyrlab
   INTEGER, INTENT(OUT), DIMENSION(80) :: Iyllab
   INTEGER, INTENT(OUT), DIMENSION(240) :: Ititl
   INTEGER, INTENT(OUT), DIMENSION(20, Ndsn) :: Ilab
   INTEGER, INTENT(OUT), DIMENSION(8) :: Itran
   INTEGER, INTENT(OUT), DIMENSION(8) :: Itunit
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: alab, yllab, yrlab
   CHARACTER(8) :: ccon, cloc, csen, ctran, ctunit
   CHARACTER(20), ALLOCATABLE, DIMENSION(:) :: clab
   INTEGER :: i, j, l
   CHARACTER(8), ALLOCATABLE, DIMENSION(:) :: lconnm, llocnm, lsennm
   CHARACTER(240) :: titl
   EXTERNAL sglabl
   !
   ! End of declarations
   !
   !        dll_export F90_SGLABL_XX

   ALLOCATE(lsennm(Ndsn))
   ALLOCATE(llocnm(Ndsn))
   ALLOCATE(lconnm(Ndsn))
   ALLOCATE(clab(Ndsn))

   DO i = 1, Ndsn
      DO l = 1, 8
         j = (i - 1) * 8 + l
         csen(l:l) = char(Isennm(j))
         cloc(l:l) = char(Ilocnm(j))
         ccon(l:l) = char(Iconnm(j))
      END DO
      lsennm(i) = csen
      llocnm(i) = cloc
      lconnm(i) = ccon
   END DO

   CALL sglabl(Ndsn, lsennm, llocnm, lconnm, Tu, Dtran, Which, Typind, Cntcon, Cntsen, Cntloc, &
         & alab, yrlab, yllab, titl, clab, ctran, ctunit)

   DO l = 1, 80
      Ialab(l) = ichar(alab(l:l))
      Iyrlab(l) = ichar(yrlab(l:l))
      Iyllab(l) = ichar(yllab(l:l))
   END DO

   DO l = 1, 240
      Ititl(l) = ichar(titl(l:l))
   END DO

   DO l = 1, 8
      Itran(l) = ichar(ctran(l:l))
      Itunit(l) = ichar(ctunit(l:l))
   END DO

   DO i = 1, Ndsn
      DO l = 1, 20
         Ilab(l, i) = ichar(clab(i)(l:l))
      END DO
   END DO

   DEALLOCATE(lsennm, llocnm, lconnm, clab)

END SUBROUTINE f90_sglabl_xx


SUBROUTINE f90_putolv(Outlev)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Outlev
   EXTERNAL putolv
   !
   ! End of declarations
   !
   !        dll_export F90_PUTOLV
   CALL putolv(Outlev)
END SUBROUTINE f90_putolv


!newaqt:durbat
SUBROUTINE f90_daanst(Nvals, Rvals)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nvals
   REAL, INTENT(IN), DIMENSION(Nvals) :: Rvals
   EXTERNAL daanst
   !
   ! End of declarations
   !

   !        dll_export F90_DAANST

   CALL daanst(Nvals, Rvals)

END SUBROUTINE f90_daanst


SUBROUTINE f90_daanwv(Dmxlev, Ncint, Rclint, Dmxdur, Ndura, Durat, Dmxlc, Ncrit, Rlclev, Sdate, &
      & Edate, Ssdate, Sedate, Tu, Ts, Nvals, Prfg, Lcout, Lcgtlt, Num, Frqnw, Snw, &
      & Sqnw, Frqpos, Spos, Sqpos, Frqneg, Sneg, Sqneg, Mnw, Mpos, Mneg, Ptnw, &
      & Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, Delt, Max, &
      & Minim, Mean, Sumsq, Lctsto, Durnam, Filnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dmxlev
   INTEGER, INTENT(IN) :: Dmxdur
   INTEGER, INTENT(IN) :: Dmxlc
   INTEGER, INTENT(IN) :: Ncint
   REAL, INTENT(IN), DIMENSION(Dmxlev) :: Rclint
   INTEGER, INTENT(IN) :: Ndura
   INTEGER, INTENT(IN), DIMENSION(Dmxdur) :: Durat
   INTEGER, INTENT(IN) :: Ncrit
   REAL, INTENT(IN), DIMENSION(Dmxlc, Dmxlev) :: Rlclev
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN), DIMENSION(2) :: Ssdate
   INTEGER, INTENT(IN), DIMENSION(2) :: Sedate
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(IN) :: Prfg
   INTEGER, INTENT(IN) :: Lcout
   INTEGER, INTENT(IN) :: Lcgtlt
   INTEGER, INTENT(OUT) :: Num
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Frqnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Snw
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Sqnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frqpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Spos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Sqpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frqneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Sneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Sqneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Mnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Mpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Mneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Ptnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Ptpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Ptneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Pt1nw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Pt1pos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Pt1neg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Frevnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frevps
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frevng
   REAL, INTENT(OUT) :: Delt
   REAL, INTENT(OUT) :: Max
   REAL, INTENT(OUT) :: Minim
   REAL, INTENT(OUT) :: Mean
   REAL, INTENT(OUT) :: Sumsq
   INTEGER, INTENT(OUT), DIMENSION(Dmxlc) :: Lctsto
   CHARACTER(*), INTENT(IN) :: Durnam
   CHARACTER(*), INTENT(IN) :: Filnam
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: dinfo, fname
   INTEGER :: punit
   EXTERNAL daanwv
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_DAANWV

   dinfo = Durnam
   fname = Filnam
   IF (fname/=" ") THEN
      punit = 10
      OPEN(UNIT = punit, FILE=fname, ERR=100)
   ELSE
      punit = 0
   END IF
   GOTO 200
   100 punit = 0

   200 CALL daanwv(dinfo, Dmxlev, Ncint, Rclint, Dmxdur, Ndura, Durat, Dmxlc, Ncrit, Rlclev, Sdate,&
         & Edate, Ssdate, Sedate, Tu, Ts, Nvals, Prfg, punit, Lcout, Lcgtlt, Num, Frqnw, &
         & Snw, Sqnw, Frqpos, Spos, Sqpos, Frqneg, Sneg, Sqneg, Mnw, Mpos, Mneg, Ptnw, &
         & Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, Delt, Max, Minim, &
         & Mean, Sumsq, Lctsto)

   IF (punit > 0) CLOSE(UNIT = punit)

END SUBROUTINE f90_daanwv


!awstat:tscbat
SUBROUTINE f90_tscbat(Npts, Yx, Nci, Class, Badval, Sdate, Edate, Tu, Ts, Dtran, Zanb, Zb, Za, &
      & Zbna, Zab, Tnum, Tsdif, Tpdif, Tsdif2, Tpdif2, Tbias, Tpbias, Stest, Etot, &
      & Cpcta, Cpctb, Label1, Label2, Filnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Npts
   REAL, INTENT(IN), DIMENSION(Npts * 2) :: Yx
   INTEGER, INTENT(IN) :: Nci
   REAL, INTENT(IN), DIMENSION(35) :: Class
   REAL, INTENT(IN), DIMENSION(2) :: Badval
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(OUT) :: Zanb
   INTEGER, INTENT(OUT) :: Zb
   INTEGER, INTENT(OUT) :: Za
   INTEGER, INTENT(OUT) :: Zbna
   INTEGER, INTENT(OUT) :: Zab
   INTEGER, INTENT(OUT) :: Tnum
   REAL, INTENT(OUT) :: Tsdif
   REAL, INTENT(OUT) :: Tpdif
   REAL, INTENT(OUT) :: Tsdif2
   REAL, INTENT(OUT) :: Tpdif2
   REAL, INTENT(OUT) :: Tbias
   REAL, INTENT(OUT) :: Tpbias
   REAL, INTENT(OUT) :: Stest
   INTEGER, INTENT(OUT), DIMENSION(8) :: Etot
   REAL, INTENT(OUT), DIMENSION(35) :: Cpcta
   REAL, INTENT(OUT), DIMENSION(35) :: Cpctb
   CHARACTER(*), INTENT(IN) :: Label1
   CHARACTER(*), INTENT(IN) :: Label2
   CHARACTER(*), INTENT(IN) :: Filnam
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: fname, lab180, lab280
   CHARACTER(1), DIMENSION(80, 2) :: ltitle
   INTEGER :: punit
   EXTERNAL cvarar, tscbwd
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_TSCBAT

   lab180 = Label1
   lab280 = Label2
   CALL cvarar(80, lab180, 80, ltitle(1, 1))
   CALL cvarar(80, lab280, 80, ltitle(1, 2))

   fname = Filnam
   IF (fname/=" ") THEN
      punit = 10
      OPEN(UNIT = punit, FILE=fname, ERR=100)
   ELSE
      fname = "compare.out"
      punit = 10
      OPEN(UNIT = punit, FILE=fname, ERR=100)
   END IF

   CALL tscbwd(Npts, Yx, ltitle, Nci, Class, punit, 0, Badval, Sdate, Edate, Tu, Ts, Dtran, Zanb, &
         & Zb, Za, Zbna, Zab, Tnum, Tsdif, Tpdif, Tsdif2, Tpdif2, Tbias, Tpbias, Stest, Etot, &
         & Cpcta, Cpctb)

   IF (punit > 0) CLOSE(UNIT = punit)
   RETURN
   100 punit = 0

END SUBROUTINE f90_tscbat


!ann:gnmexe
SUBROUTINE f90_gnmexe(Wdmsfl, Dsn, Fctn, Nin, Tstep1, Tunit1, Tsdate, Edate, Rval, K1, Messfl, &
      & Retc, Filnam, Cscen, Cloc, Ccons)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: KSIZ = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(3) :: Dsn
   INTEGER, INTENT(IN) :: Fctn
   INTEGER, INTENT(IN) :: Nin
   INTEGER, INTENT(IN) :: Tstep1
   INTEGER, INTENT(IN) :: Tunit1
   INTEGER, INTENT(IN), DIMENSION(6) :: Tsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   REAL, INTENT(IN), DIMENSION(2) :: Rval
   INTEGER, INTENT(IN) :: K1
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(OUT) :: Retc
   CHARACTER(*), INTENT(IN) :: Filnam
   CHARACTER(*), INTENT(IN) :: Cscen
   CHARACTER(*), INTENT(IN) :: Cloc
   CHARACTER(*), INTENT(IN) :: Ccons
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(KSIZ) :: c1, c2
   CHARACTER(8) :: cons, loc, scen
   INTEGER :: errflg, fltabl, i, kount, saind, salen, sum, tblsiz
   CHARACTER(80) :: fname
   CHARACTER(1), DIMENSION(8) :: idcons, idlocn, idscen
   INTEGER, DIMENSION(3) :: tstep, tunit
   EXTERNAL cvarar, gnmexe, wdbsac, wddscl
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_GNMEXE

   Retc = 0
   tstep(1) = Tstep1
   tstep(2) = Tstep1
   tstep(3) = Tstep1
   tunit(1) = Tunit1
   tunit(2) = Tunit1
   tunit(3) = Tunit1

   !output data set does not exist, copy input attrib
   CALL wddscl(Wdmsfl, Dsn(2), Wdmsfl, Dsn(1), 0, Retc)

   IF (Retc == 0) THEN
      !put attribute for scenario name
      saind = 288
      salen = 8
      scen = Cscen
      CALL cvarar(salen, scen, salen, idscen)
      CALL wdbsac(Wdmsfl, Dsn(1), Messfl, saind, salen, idscen, Retc)
      !put attribute for constituent name
      saind = 289
      salen = 8
      cons = Ccons
      CALL cvarar(salen, cons, salen, idcons)
      CALL wdbsac(Wdmsfl, Dsn(1), Messfl, saind, salen, idcons, Retc)
      !put attribute for location name
      saind = 290
      salen = 8
      loc = Cloc
      CALL cvarar(salen, loc, salen, idlocn)
      CALL wdbsac(Wdmsfl, Dsn(1), Messfl, saind, salen, idlocn, Retc)
   END IF

   IF (Retc == 0 .AND. Fctn == 24) THEN
      !open file for table
      fname = Filnam
      IF (fname/=" ") THEN
         fltabl = 10
         OPEN(UNIT = fltabl, FILE=fname, ERR=100)
         i = 0
         Loop_1_1: DO
            i = i + 1
            READ(fltabl, *, END=20, ERR=20) c1(i), c2(i)
            IF (i > 1) THEN
               !C1 must be increasing function
               !problem with C1 values
               IF (c1(i) <= c1(i - 1)) Retc = 1
            END IF
            IF (i >= KSIZ) THEN
               i = i + 1
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
         20 tblsiz = i - 1
         !not enough values read
         IF (tblsiz <= 1) Retc = 1
         !close table file
         IF (fltabl > 0) CLOSE(UNIT = fltabl)
      ELSE
         Retc = 1
      END IF
   ELSE IF (Retc == 0) THEN
      !table size is 1 for all other options
      tblsiz = 1
      c1(1) = Rval(1)
      c2(1) = Rval(2)
   END IF

   IF (Retc == 0) THEN
      CALL gnmexe(Wdmsfl, Dsn, Fctn, Nin, tstep, tunit, Tsdate, Edate, tblsiz, c1, c2, K1, errflg, &
            & sum, kount)
      Retc = errflg
      IF (Retc == 0) THEN
         !if no errors add to time series buffer
         !CALL TSDSGN (WDMSFL,DSN(1))
      END IF
   END IF

   RETURN
   100 Retc = 1

END SUBROUTINE f90_gnmexe


!ann:gmanex
SUBROUTINE f90_gmanex(Messfl, Wdmsfl, Dsn, Tstep, Tunit, Sdate, Edate, Interp, C1, Dexist, Errcod, &
      & Crecod, Cscen, Cloc, Ccons)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN) :: Interp
   REAL, INTENT(IN) :: C1
   INTEGER, INTENT(IN) :: Dexist
   INTEGER, INTENT(OUT) :: Errcod
   INTEGER, INTENT(OUT) :: Crecod
   CHARACTER(*), INTENT(IN) :: Cscen
   CHARACTER(*), INTENT(IN) :: Cloc
   CHARACTER(*), INTENT(IN) :: Ccons
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cons, loc, scen
   CHARACTER(1), DIMENSION(8) :: idcons, idlocn, idscen
   INTEGER :: retc, saind, salen
   CHARACTER(1), DIMENSION(4) :: tstype
   EXTERNAL cvarar, gmanex, wdbsac
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_GMANEX

   !write (*,*) 'in f90_gmanex',dsn,tstep,tunit,sdate,edate,interp,c1
   CALL gmanex(Messfl, Wdmsfl, Dsn, Tstep, Tunit, Sdate, Edate, Interp, C1, Errcod, Crecod)
   !write (*,*) 'completed gmanex',errcod,crecod

   IF (Crecod == 1 .AND. Dexist == 0) THEN
      !created this data set, put attribute for scenario name
      saind = 288
      salen = 8
      scen = Cscen
      CALL cvarar(salen, scen, salen, idscen)
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, idscen, retc)
      !put attribute for constituent name
      saind = 289
      salen = 8
      cons = Ccons
      CALL cvarar(salen, cons, salen, idcons)
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, idcons, retc)
      !put attribute for tstype
      saind = 1
      salen = 4
      cons = Ccons
      CALL cvarar(salen, cons, salen, tstype)
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, tstype, retc)
      !put attribute for location name
      saind = 290
      salen = 8
      loc = Cloc
      CALL cvarar(salen, loc, salen, idlocn)
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, idlocn, retc)
      IF (retc == 0) THEN
         !if no errors add to time series buffer
         !CALL TSDSGN (WDMSFL,DSN)
      END IF
   END IF

END SUBROUTINE f90_gmanex


!ann:gnttrn
SUBROUTINE f90_gnttrn(Messfl, Wdmsfl, Dsn, Naoro, Dates, Tranf, Tstep, Tunit, Crtflg, Cmpflg, &
      & Retcod, Flag1, Cscen, Cloc, Ccons)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(2) :: Dsn
   INTEGER, INTENT(IN) :: Naoro
   INTEGER, INTENT(IN), DIMENSION(6, 3) :: Dates
   INTEGER, INTENT(IN) :: Tranf
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(OUT) :: Crtflg
   INTEGER, INTENT(OUT) :: Cmpflg
   INTEGER, INTENT(OUT) :: Retcod
   INTEGER, INTENT(OUT) :: Flag1
   CHARACTER(*), INTENT(IN) :: Cscen
   CHARACTER(*), INTENT(IN) :: Cloc
   CHARACTER(*), INTENT(IN) :: Ccons
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(2) :: atribi, indxi
   REAL, DIMENSION(1) :: atribr
   CHARACTER(8) :: cons, loc, scen
   INTEGER :: dtran, flag2, flgts, flgtu, i, lret, numi, numr, retc, saind, salen
   INTEGER, DIMENSION(6, 2) :: dumdat
   CHARACTER(1), DIMENSION(8) :: idcons, idlocn, idscen
   INTEGER, DIMENSION(1) :: indxr
   INTEGER, DIMENSION(6) :: itmp
   EXTERNAL ckbdry, cmptim, copyi, cvarar, gnttrn, wdainf, wdbsac
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_GNTTRN

   dtran = Tranf

   Flag1 = 0
   IF (Naoro == 2 .OR. Naoro == 3) THEN
      !data set exists, check it
      numi = 2
      indxi(1) = 33
      indxi(2) = 17
      numr = 1
      indxr(1) = 32
      CALL wdainf(Wdmsfl, Dsn(2), numi, numr, indxi, indxr, dumdat, atribi, atribr, lret)
      IF (lret == 0 .OR. lret == -6 .OR. lret == -107) THEN
         !data set exists, are time steps compatible?
         CALL cmptim(Tunit, Tstep, atribi(2), atribi(1), flgts, flgtu)
         IF (flgts == 1 .OR. flgtu == -1) THEN
            !time steps are not compatible
            Flag1 = 2
         ELSE
            Flag1 = 0
            DO i = 1, 3
               CALL copyi(6, Dates(1, i), itmp)
               CALL ckbdry(itmp, Tstep, Tunit, flag2)
               !date is not compatible with time step
               IF (flag2/=0) Flag1 = 1
            END DO
         END IF
      END IF
   END IF

   Crtflg = 0
   Retcod = 0
   !write (*,*) dates
   IF (Flag1 == 0) CALL gnttrn(Messfl, Wdmsfl, Dsn, Naoro, Dates, dtran, Tstep, Tunit, Crtflg, &
         & Cmpflg, Retcod)

   IF (Crtflg == 1 .AND. Retcod == 0) THEN
      !created this data set, put attribute for scenario name
      saind = 288
      salen = 8
      scen = Cscen
      CALL cvarar(salen, scen, salen, idscen)
      CALL wdbsac(Wdmsfl, Dsn(2), Messfl, saind, salen, idscen, retc)
      !put attribute for constituent name
      saind = 289
      salen = 8
      cons = Ccons
      CALL cvarar(salen, cons, salen, idcons)
      CALL wdbsac(Wdmsfl, Dsn(2), Messfl, saind, salen, idcons, retc)
      !put attribute for location name
      saind = 290
      salen = 8
      loc = Cloc
      CALL cvarar(salen, loc, salen, idlocn)
      CALL wdbsac(Wdmsfl, Dsn(2), Messfl, saind, salen, idlocn, retc)
      IF (retc == 0) THEN
         !if no errors add to time series buffer
         !CALL TSDSGN (WDMSFL,DSN(2))
      END IF
   END IF

END SUBROUTINE f90_gnttrn


!newaqt:umakpr
SUBROUTINE f90_umakpr(Wdmsfl, Outlev, Resmfg, Runfg, Spout, Unit, Sdatim, Edatim, Expfg, Retcod, &
      & Rchnam, Connam, Arenam, Ftbnam, Lunam, Metnam, Newname, Rninfo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Resmfg
   INTEGER, INTENT(IN) :: Runfg
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Unit
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Expfg
   INTEGER, INTENT(OUT) :: Retcod
   CHARACTER(*), INTENT(IN) :: Rchnam
   CHARACTER(*), INTENT(IN) :: Connam
   CHARACTER(*), INTENT(IN) :: Arenam
   CHARACTER(*), INTENT(IN) :: Ftbnam
   CHARACTER(*), INTENT(IN) :: Lunam
   CHARACTER(*), INTENT(IN) :: Metnam
   CHARACTER(*), INTENT(IN) :: Newname
   CHARACTER(*), INTENT(IN) :: Rninfo
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cscen
   INTEGER, DIMENSION(5) :: files, rdbfg
   INTEGER :: ilen, uftab
   CHARACTER(80) :: info80, name1, name2, name3, name4, name5, name6, wdmnam
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL umakpr
   !
   ! End of declarations
   !
   !     supervisor subroutine to prepare to create a uci file
   !     from gis output files

   !        DLL_EXPORT F90_UMAKPR

   cscen = Newname
   info80 = Rninfo

   name1 = Connam
   files(1) = 11
   OPEN(UNIT = files(1), FILE=name1, ERR=99999)
   ilen = lenstr(80, name1)
   IF (name1(ilen - 2:ilen) == "RDB" .OR. name1(ilen - 2:ilen) == "rdb") THEN
      rdbfg(1) = 1
   ELSE
      rdbfg(1) = 0
   END IF

   name2 = Rchnam
   files(2) = 12
   OPEN(UNIT = files(2), FILE=name2, ERR=99999)
   ilen = lenstr(80, name2)
   IF (name2(ilen - 2:ilen) == "RDB" .OR. name2(ilen - 2:ilen) == "rdb") THEN
      rdbfg(2) = 1
   ELSE
      rdbfg(2) = 0
   END IF

   name3 = Lunam
   IF (name3/="<none>") THEN
      files(3) = 13
      OPEN(UNIT = files(3), FILE=name3, ERR=99999)
      ilen = lenstr(80, name3)
      IF (name3(ilen - 2:ilen) == "RDB" .OR. name3(ilen - 2:ilen) == "rdb") THEN
         rdbfg(3) = 1
      ELSE
         rdbfg(3) = 0
      END IF
   ELSE
      files(3) = 0
      rdbfg(3) = 0
   END IF

   name4 = Arenam
   files(4) = 14
   OPEN(UNIT = files(4), FILE=name4, ERR=99999)
   ilen = lenstr(80, name4)
   IF (name4(ilen - 2:ilen) == "RDB" .OR. name4(ilen - 2:ilen) == "rdb") THEN
      rdbfg(4) = 1
   ELSE
      rdbfg(4) = 0
   END IF

   name5 = Metnam
   IF (name5/="<none>") THEN
      files(5) = 15
      OPEN(UNIT = files(5), FILE=name5, ERR=99999)
      ilen = lenstr(80, name5)
      IF (name5(ilen - 2:ilen) == "RDB" .OR. name5(ilen - 2:ilen) == "rdb") THEN
         rdbfg(5) = 1
      ELSE
         rdbfg(5) = 0
      END IF
   ELSE
      files(5) = 0
      rdbfg(5) = 0
   END IF

   name6 = Ftbnam
   uftab = 16
   OPEN(UNIT = uftab, FILE=name6, ERR=99999)

   INQUIRE(UNIT = Wdmsfl, NAME=wdmnam)

   !write(*,*) 'into umakpr'
   CALL umakpr(cscen, Outlev, Resmfg, Runfg, Spout, Unit, Sdatim, Edatim, info80, Expfg, wdmnam, &
         & Wdmsfl, uftab, files, rdbfg, Retcod)
   !write(*,*) 'out of umakpr'

   CLOSE(UNIT = files(1))
   CLOSE(UNIT = files(2))
   IF (files(3) > 0) CLOSE(UNIT = files(3))
   CLOSE(UNIT = files(4))
   IF (files(5) > 0) CLOSE(UNIT = files(5))
   CLOSE(UNIT = uftab)

   99999 END SUBROUTINE f90_umakpr


!newaqt:umakdo
SUBROUTINE f90_umakdo(Messfl, Expfg, Newname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Expfg
   CHARACTER(*), INTENT(IN) :: Newname
   !
   ! Local variable declarations
   !
   INTEGER :: messu, outfl
   CHARACTER(80) :: ucinam
   EXTERNAL umakdo
   !
   ! End of declarations
   !
   !     make a new uci file

   !        DLL_EXPORT F90_UMAKDO

   ucinam = Newname // ".UCI"
   outfl = 17
   OPEN(UNIT = outfl, FILE=ucinam, ERR=99999)

   messu = 99

   !write(*,*) 'into umakdo'
   CALL umakdo(Messfl, messu, outfl, Expfg)
   !write(*,*) 'out of umakdo'

   CLOSE(UNIT = outfl)

   99999 END SUBROUTINE f90_umakdo


!newaqt:simnet
SUBROUTINE f90_simnet(Irank, Rlarge, Rsmall, Retcod, Rchnam, Connam, Arenam, Lunam, Orchnam, &
      & Oconnam, Oarenam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Irank
   REAL, INTENT(IN) :: Rlarge
   REAL, INTENT(IN) :: Rsmall
   INTEGER, INTENT(OUT) :: Retcod
   CHARACTER(*), INTENT(IN) :: Rchnam
   CHARACTER(*), INTENT(IN) :: Connam
   CHARACTER(*), INTENT(IN) :: Arenam
   CHARACTER(*), INTENT(IN) :: Lunam
   CHARACTER(*), INTENT(IN) :: Orchnam
   CHARACTER(*), INTENT(IN) :: Oconnam
   CHARACTER(*), INTENT(IN) :: Oarenam
   !
   ! Local variable declarations
   !
   INTEGER :: expfg, funare, funcon, funrch, ilen
   INTEGER, DIMENSION(5) :: files, rdbfg
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(80) :: name1, name2, name3, name4, oname1, oname2, oname4
   EXTERNAL chkrch, gisrea, gissim
   !
   ! End of declarations
   !
   !     simplify a network of reaches

   !        DLL_EXPORT F90_SIMNET

   name1 = Connam
   files(1) = 11
   !write (*,*) 'opening ',name1,files(1)
   OPEN(UNIT = files(1), FILE=name1, ERR=100)
   ilen = lenstr(80, name1)
   IF (name1(ilen - 2:ilen) == "RDB" .OR. name1(ilen - 2:ilen) == "rdb") THEN
      rdbfg(1) = 1
   ELSE
      rdbfg(1) = 0
   END IF

   name2 = Rchnam
   files(2) = 12
   !write (*,*) 'opening ',name2,files(2)
   OPEN(UNIT = files(2), FILE=name2, ERR=100)
   ilen = lenstr(80, name2)
   IF (name2(ilen - 2:ilen) == "RDB" .OR. name2(ilen - 2:ilen) == "rdb") THEN
      rdbfg(2) = 1
   ELSE
      rdbfg(2) = 0
   END IF

   name3 = Lunam
   IF (name3/="<none>") THEN
      files(3) = 13
      !write (*,*) 'opening ',name3,files(3)
      OPEN(UNIT = files(3), FILE=name3, ERR=100)
      ilen = lenstr(80, name3)
      IF (name3(ilen - 2:ilen) == "RDB" .OR. name3(ilen - 2:ilen) == "rdb") THEN
         rdbfg(3) = 1
      ELSE
         rdbfg(3) = 0
      END IF
      expfg = 1
   ELSE
      files(3) = 0
      rdbfg(3) = 0
      expfg = 0
   END IF

   name4 = Arenam
   files(4) = 14
   !write (*,*) 'opening ',name4,files(4)
   OPEN(UNIT = files(4), FILE=name4, ERR=100)
   ilen = lenstr(80, name4)
   IF (name4(ilen - 2:ilen) == "RDB" .OR. name4(ilen - 2:ilen) == "rdb") THEN
      rdbfg(4) = 1
   ELSE
      rdbfg(4) = 0
   END IF

   files(5) = 0
   rdbfg(5) = 0

   oname1 = Oconnam
   funcon = 16
   !write (*,*) 'opening ',oname1,funcon
   OPEN(UNIT = funcon, FILE=oname1, ERR=100)

   oname2 = Orchnam
   funrch = 17
   !write (*,*) 'opening ',oname2,funrch
   OPEN(UNIT = funrch, FILE=oname2, ERR=100)

   oname4 = Oarenam
   funare = 18
   !write (*,*) 'opening ',oname4,funare
   OPEN(UNIT = funare, FILE=oname4, ERR=100)

   !write (*,*) 'about to call gisrea with files = ',files
   CALL gisrea(files, rdbfg, expfg, Retcod)
   !check for proper reach ordering
   IF (Retcod >= 0) CALL chkrch(Retcod)
   !write (*,*) 'returned from gisrea with retcod = ',retcod
   !write (*,*) 'calling gissim'
   !write (*,*) 'returned from gissim with retcod = ',retcod
   IF (Retcod >= 0) CALL gissim(Irank, Rlarge, Rsmall, funrch, funare, funcon, Retcod)

   GOTO 200
   100 Retcod = -2

   200 CLOSE(UNIT = files(1))
   CLOSE(UNIT = files(2))
   IF (files(3) > 0) CLOSE(UNIT = files(3))
   CLOSE(UNIT = files(4))
   IF (files(5) > 0) CLOSE(UNIT = files(5))
   CLOSE(UNIT = funare)
   CLOSE(UNIT = funcon)
   CLOSE(UNIT = funrch)

END SUBROUTINE f90_simnet


!newaqt:ucgnrc
SUBROUTINE f90_ucgnrc(Nr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Nr
   EXTERNAL ucgnrc
   !
   ! End of declarations
   !
   !     get number of reaches for new uci

   !        DLL_EXPORT F90_UCGNRC

   CALL ucgnrc(Nr)

END SUBROUTINE f90_ucgnrc


!newaqt:ucgnco
SUBROUTINE f90_ucgnco(Nc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Nc
   EXTERNAL ucgnco
   !
   ! End of declarations
   !
   !     get number of reach connections for new uci

   !        DLL_EXPORT F90_UCGNCO

   CALL ucgnco(Nc)

END SUBROUTINE f90_ucgnco


!newaqt:ucgnla
SUBROUTINE f90_ucgnla(Nl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Nl
   EXTERNAL ucgnla
   !
   ! End of declarations
   !
   !     get number of land uses for new uci

   !        DLL_EXPORT F90_UCGNLA

   CALL ucgnla(Nl)

END SUBROUTINE f90_ucgnla


!newaqt:ucgnex
SUBROUTINE f90_ucgnex(Ne)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ne
   EXTERNAL ucgnex
   !
   ! End of declarations
   !
   !     get number of external source data sets for new uci

   !        DLL_EXPORT F90_UCGNEX

   CALL ucgnex(Ne)

END SUBROUTINE f90_ucgnex


!newaqt:ucgnme
SUBROUTINE f90_ucgnme(Nm, Ne)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Nm
   INTEGER, INTENT(OUT) :: Ne
   EXTERNAL ucgnme
   !
   ! End of declarations
   !
   !     get number of met segments for new uci

   !        DLL_EXPORT F90_UCGNME

   CALL ucgnme(Nm, Ne)

END SUBROUTINE f90_ucgnme


!newaqt:ucgout
SUBROUTINE f90_ucgout(Nr, Out)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nr
   INTEGER, INTENT(OUT), DIMENSION(*) :: Out
   EXTERNAL ucgout
   !
   ! End of declarations
   !
   !     get number of external targets for new uci

   !        DLL_EXPORT F90_UCGOUT

   CALL ucgout(Nr, Out)

END SUBROUTINE f90_ucgout


!newaqt:ucgirc
SUBROUTINE f90_ucgirc_xx(Ir, Iname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ir
   INTEGER, INTENT(OUT), DIMENSION(12) :: Iname
   !
   ! Local variable declarations
   !
   CHARACTER(12) :: cname
   INTEGER :: l
   EXTERNAL ucgirc
   !
   ! End of declarations
   !
   !     get name of this reach for new uci

   !        DLL_EXPORT F90_UCGIRC_XX

   CALL ucgirc(Ir, cname)
   DO l = 1, 12
      Iname(l) = ichar(cname(l:l))
   END DO

END SUBROUTINE f90_ucgirc_xx


!iowdm:watinp
SUBROUTINE f90_watini(Watnam, Inwat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Watnam
   INTEGER, INTENT(IN) :: Inwat
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: fname
   EXTERNAL watini
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_WATINI

   fname = Watnam
   !OPEN(UNIT=INWAT,FILE=FNAME,CARRIAGECONTROL="LIST")
   OPEN(UNIT = Inwat, FILE=fname)

   CALL watini

END SUBROUTINE f90_watini


!iowdm:watinp
SUBROUTINE f90_wathed_xx(Messfl, Inwat, Ival, Rval, Isit, Ityp, Id, Iname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Inwat
   INTEGER, INTENT(OUT), DIMENSION(6) :: Ival
   REAL, INTENT(OUT), DIMENSION(7) :: Rval
   INTEGER, INTENT(OUT), DIMENSION(2) :: Isit
   INTEGER, INTENT(OUT), DIMENSION(4) :: Ityp
   INTEGER, INTENT(OUT), DIMENSION(8) :: Id
   INTEGER, INTENT(OUT), DIMENSION(48) :: Iname
   !
   ! Local variable declarations
   !
   CHARACTER(2) :: csite
   CHARACTER(8) :: cstaid
   CHARACTER(48) :: cstanm
   CHARACTER(4) :: ctstyp
   INTEGER :: l
   EXTERNAL wathed
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_WATHED_XX

   CALL wathed(Messfl, Inwat, Ival, Rval, csite, ctstyp, cstaid, cstanm)
   DO l = 1, 8
      Id(l) = ichar(cstaid(l:l))
   END DO
   DO l = 1, 48
      Iname(l) = ichar(cstanm(l:l))
   END DO
   DO l = 1, 2
      Isit(l) = ichar(csite(l:l))
   END DO
   DO l = 1, 4
      Ityp(l) = ichar(ctstyp(l:l))
   END DO

END SUBROUTINE f90_wathed_xx


!iowdm:watinp
SUBROUTINE f90_watinp(Messfl, Inwat, Wdmsfl, Retcod, Ival, Rval, Cscen, Cloc, Ccons, Id, Name, &
      & Site, Type)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Inwat
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Retcod
   INTEGER, INTENT(IN), DIMENSION(6) :: Ival
   REAL, INTENT(IN), DIMENSION(7) :: Rval
   CHARACTER(*), INTENT(IN) :: Cscen
   CHARACTER(*), INTENT(IN) :: Cloc
   CHARACTER(*), INTENT(IN) :: Ccons
   CHARACTER(*), INTENT(IN) :: Id
   CHARACTER(*), INTENT(IN) :: Name
   CHARACTER(*), INTENT(IN) :: Site
   CHARACTER(*), INTENT(IN) :: Type
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ccons8, cloc8, cscen8, id8
   CHARACTER(48) :: cname
   INTEGER :: fe
   CHARACTER(2) :: site2
   CHARACTER(4) :: type4
   EXTERNAL watinp
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_WATINP

   cscen8 = Cscen
   cloc8 = Cloc
   ccons8 = Ccons
   id8 = Id
   cname = Name
   site2 = Site
   type4 = Type

   fe = 99

   CALL watinp(Messfl, Wdmsfl, fe, Inwat, Ival, Rval, cscen8, cloc8, ccons8, id8, cname, site2, &
         & type4, Retcod)

END SUBROUTINE f90_watinp


!iowdm:watclo
SUBROUTINE f90_watclo(Inwat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inwat
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_WATCLO

   CLOSE(UNIT = Inwat)

END SUBROUTINE f90_watclo


!iowdm:tsflat
SUBROUTINE f90_tsflat(Wdmsfl, Dsn, Filnam, Ihead, Dafmt, Beflg, Ts, Tu, Qc, Ov, Tsfill, Bsdate, &
      & Bedate, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(*), INTENT(IN) :: Filnam
   INTEGER, INTENT(IN) :: Ihead
   CHARACTER(*), INTENT(IN) :: Dafmt
   INTEGER, INTENT(IN) :: Beflg
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Qc
   INTEGER, INTENT(IN) :: Ov
   REAL, INTENT(IN) :: Tsfill
   INTEGER, INTENT(IN), DIMENSION(6) :: Bsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Bedate
   INTEGER, INTENT(OUT) :: Iret
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: fname, ldafmt
   INTEGER :: sfile
   EXTERNAL tsflat
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_TSFLAT

   ldafmt = Dafmt

   sfile = 10
   fname = Filnam
   OPEN(UNIT = sfile, FILE=fname, ERR=100)

   CALL tsflat(Wdmsfl, Dsn, sfile, Ihead, ldafmt, Beflg, Ts, Tu, Qc, Ov, Tsfill, Bsdate, Bedate, &
         & Iret)

   GOTO 200
   100 Iret = -2
   200 CLOSE(UNIT = sfile)

END SUBROUTINE f90_tsflat


!iowdm:inwbat
SUBROUTINE f90_infree(Wdmfl, Dstype, Dsn, Dsninc, Dsnf, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Dsninc
   INTEGER, INTENT(OUT) :: Dsnf
   INTEGER, INTENT(OUT) :: Retc
   EXTERNAL infree
   !
   ! End of declarations
   !
   !        DLL_EXPORT F90_INFREE

   CALL infree(Wdmfl, Dstype, Dsn, Dsninc, Dsnf, Retc)

END SUBROUTINE f90_infree


!newaqt:stspec
SUBROUTINE f90_stspgg_xx(Initfg, Retcod, Iname, Idesc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Initfg
   INTEGER, INTENT(OUT) :: Retcod
   INTEGER, INTENT(OUT), DIMENSION(6) :: Iname
   INTEGER, INTENT(OUT), DIMENSION(64) :: Idesc
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: gdesc
   CHARACTER(6) :: gname
   INTEGER :: l, uvqfil
   EXTERNAL stspgg
   !
   ! End of declarations
   !
   !     get group name and description for special actions translator

   !        DLL_EXPORT F90_STSPGG_XX

   uvqfil = 11
   IF (Initfg == 1) OPEN(UNIT = uvqfil, FILE="uvquan.inp", ERR=100)

   CALL stspgg(uvqfil, Initfg, gname, gdesc, Retcod)
   DO l = 1, 6
      Iname(l) = ichar(gname(l:l))
   END DO
   DO l = 1, 64
      Idesc(l) = ichar(gdesc(l:l))
   END DO

   IF (Retcod/=0) CLOSE(UNIT = uvqfil)

   RETURN
   !error opening file
   100 Retcod = -1

END SUBROUTINE f90_stspgg_xx


!newaqt:stspec
SUBROUTINE f90_stspgu_xx(Initfg, Retcod, Iname, Igroup, Idesc, Ivname, Umin, Umax, Udef, Intfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Initfg
   INTEGER, INTENT(OUT) :: Retcod
   INTEGER, INTENT(OUT), DIMENSION(6) :: Iname
   INTEGER, INTENT(OUT), DIMENSION(6) :: Igroup
   INTEGER, INTENT(OUT), DIMENSION(64) :: Idesc
   INTEGER, INTENT(OUT), DIMENSION(6) :: Ivname
   REAL, INTENT(OUT) :: Umin
   REAL, INTENT(OUT) :: Umax
   REAL, INTENT(OUT) :: Udef
   INTEGER, INTENT(OUT) :: Intfg
   !
   ! Local variable declarations
   !
   CHARACTER(6) :: cgroup, uvname, uvquan
   INTEGER :: l, uvqfil
   CHARACTER(64) :: uvdesc
   EXTERNAL stspgu
   !
   ! End of declarations
   !
   !     get uvquan name and description for special actions translator

   !        DLL_EXPORT F90_STSPGU_XX

   uvqfil = 11
   IF (Initfg == 1) OPEN(UNIT = uvqfil, FILE="uvquan.inp", ERR=100)

   CALL stspgu(uvqfil, uvquan, cgroup, uvdesc, uvname, Umin, Umax, Udef, Intfg, Retcod)
   DO l = 1, 6
      Iname(l) = ichar(uvquan(l:l))
   END DO
   DO l = 1, 6
      Igroup(l) = ichar(cgroup(l:l))
   END DO
   DO l = 1, 6
      Ivname(l) = ichar(uvname(l:l))
   END DO
   DO l = 1, 64
      Idesc(l) = ichar(uvdesc(l:l))
   END DO

   IF (Retcod/=0) CLOSE(UNIT = uvqfil)

   RETURN
   !error opening file
   100 Retcod = -1

END SUBROUTINE f90_stspgu_xx


!newaqt:stspec
SUBROUTINE f90_stspfn_xx(Intfg, Key, Idat, Aval, Iac, Icond, Uvname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Intfg
   INTEGER, INTENT(INOUT) :: Key
   INTEGER, INTENT(OUT), DIMENSION(5) :: Idat
   REAL, INTENT(OUT) :: Aval
   INTEGER, INTENT(OUT), DIMENSION(3) :: Iac
   INTEGER, INTENT(OUT), DIMENSION(64) :: Icond
   CHARACTER(*), INTENT(IN) :: Uvname
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: acond
   CHARACTER(1), DIMENSION(3) :: cac
   INTEGER :: l
   CHARACTER(6) :: uvn6
   EXTERNAL stspfn
   !
   ! End of declarations
   !
   !     find next use of this uvquan within the special actions block

   !        DLL_EXPORT F90_STSPFN_XX

   uvn6 = Uvname

   CALL stspfn(uvn6, Intfg, Key, Idat, Aval, cac, acond)

   DO l = 1, 3
      Iac(l) = ichar(cac(l))
   END DO
   DO l = 1, 64
      Icond(l) = ichar(acond(l:l))
   END DO

END SUBROUTINE f90_stspfn_xx


!newaqt:stspec
SUBROUTINE f90_stsppn(Akey, Aval, Intfg, Idates, Ac)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Akey
   REAL, INTENT(IN) :: Aval
   INTEGER, INTENT(IN) :: Intfg
   INTEGER, INTENT(IN) :: Idates
   CHARACTER(*), INTENT(IN) :: Ac
   !
   ! Local variable declarations
   !
   CHARACTER(3) :: cac
   EXTERNAL stsppn
   !
   ! End of declarations
   !
   !     put uvquan name line to special actions block

   !        DLL_EXPORT F90_STSPPN

   cac = Ac

   CALL stsppn(Akey, Aval, Intfg, Idates, cac)

END SUBROUTINE f90_stsppn


!util:utsort
SUBROUTINE f90_asrtrp(Cnt, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Cnt
   REAL, DIMENSION(Cnt) :: Rval
   EXTERNAL asrtrp
   !
   ! End of declarations
   !
   !        dll_export F90_ASRTRP

   CALL asrtrp(Cnt, Rval)

END SUBROUTINE f90_asrtrp


!adwdm:wdmess
SUBROUTINE f90_wdlbax(Wdmsfl, Dsn, Dstype, Ndn, Nup, Nsa, Nsasp, Ndp, Psa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(IN) :: Ndn
   INTEGER, INTENT(IN) :: Nup
   INTEGER, INTENT(IN) :: Nsa
   INTEGER, INTENT(IN) :: Nsasp
   INTEGER, INTENT(IN) :: Ndp
   INTEGER, INTENT(OUT) :: Psa
   EXTERNAL wdlbax
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_WDLBAX

   CALL wdlbax(Wdmsfl, Dsn, Dstype, Ndn, Nup, Nsa, Nsasp, Ndp, Psa)

END SUBROUTINE f90_wdlbax


!adwdm:wdmess
SUBROUTINE f90_wddsdl(Wdmsfl, Dsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(256) :: msg
   EXTERNAL log_msg, wddsdl
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_WDDSDL

   WRITE(msg, *) "HASS_ENT:F90_WDDSDL:ENTRY:", Wdmsfl, Dsn, Retcod
   CALL log_msg(msg)
   CALL wddsdl(Wdmsfl, Dsn, Retcod)
   WRITE(msg, *) "HASSENT:F90_WDDSDL:EXIT: ", Wdmsfl, Dsn, Retcod
   CALL log_msg(msg)

END SUBROUTINE f90_wddsdl


!newaqt:utdir
SUBROUTINE f90_tsdsgn(Wdmsfl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   EXTERNAL tsdsgn
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_TSDSGN

   CALL tsdsgn(Wdmsfl, Dsn)

END SUBROUTINE f90_tsdsgn


!newaqt:ucirept
FUNCTION f90_repext(Repid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: f90_repext
   INTEGER, INTENT(IN) :: Repid
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: repext
   !
   ! End of declarations
   !
   !     check to see if a standard report exists
   !        dll_export F90_REPEXT

   f90_repext = repext(Repid)

END FUNCTION f90_repext


!newaqt:ucirept
SUBROUTINE f90_addrept(Wdmsfl, Repid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Repid
   EXTERNAL addrept
   !
   ! End of declarations
   !
   !     add a standard report

   !        DLL_EXPORT F90_ADDREPT

   CALL addrept(Wdmsfl, Repid)

END SUBROUTINE f90_addrept


!newaqt:ucirept
SUBROUTINE f90_delrept(Repid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Repid
   EXTERNAL delrept
   !
   ! End of declarations
   !
   !     delete a standard report

   !        DLL_EXPORT F90_DELREPT

   CALL delrept(Repid)

END SUBROUTINE f90_delrept


!newaqt:ucirept
SUBROUTINE f90_delallr
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL delallr
   !
   ! End of declarations
   !
   !     delete all reports

   !        DLL_EXPORT F90_DELALLR

   CALL delallr

END SUBROUTINE f90_delallr


!newaqt:ucirept
SUBROUTINE f90_addbmp(Wdmsfl, Bmpid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Bmpid
   EXTERNAL addbmp
   !
   ! End of declarations
   !
   !     add bmp tables

   !        DLL_EXPORT F90_ADDBMP

   CALL addbmp(Wdmsfl, Bmpid)

END SUBROUTINE f90_addbmp


!newaqt:getocr
SUBROUTINE f90_getocr(Itype, Noccur)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Itype
   INTEGER, INTENT(OUT) :: Noccur
   EXTERNAL getocr
   !
   ! End of declarations
   !
   !     get number of occurrances of this table

   !        DLL_EXPORT F90_GETOCR

   CALL getocr(Itype, Noccur)

END SUBROUTINE f90_getocr


!wdm:wdsagy
SUBROUTINE f90_wdsagy_xx(Wdmsfl, Id, Len, Type, Atmin, Atmax, Atdef, Hlen, Hrec, Hpos, Vlen, &
      & Aname, Adesc, Avalid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(OUT) :: Len
   INTEGER, INTENT(OUT) :: Type
   REAL, INTENT(OUT) :: Atmin
   REAL, INTENT(OUT) :: Atmax
   REAL, INTENT(OUT) :: Atdef
   INTEGER, INTENT(OUT) :: Hlen
   INTEGER, INTENT(OUT) :: Hrec
   INTEGER, INTENT(OUT) :: Hpos
   INTEGER, INTENT(OUT) :: Vlen
   INTEGER, INTENT(OUT), DIMENSION(*) :: Aname
   INTEGER, INTENT(OUT), DIMENSION(*) :: Adesc
   INTEGER, INTENT(OUT), DIMENSION(*) :: Avalid
   !
   ! Local variable declarations
   !
   INTEGER :: dptr, i, ilen, sarqwd, saupfg
   CHARACTER(1), DIMENSION(47) :: sadesc
   CHARACTER(6) :: sanam
   CHARACTER(1), DIMENSION(240) :: satval
   EXTERNAL wadgdf, wadgds, wadghl, wadgra, wadgva, wdsagy
   !
   ! End of declarations
   !
   !     get characteristics of this wdm search attribute

   !        DLL_EXPORT F90_WDSAGY_XX

   CALL wdsagy(Wdmsfl, Id, sanam, dptr, Type, Len, sarqwd, saupfg)
   IF (dptr > 0) THEN
      CALL wadgds(Wdmsfl, dptr, sadesc)
      CALL wadgra(Wdmsfl, dptr, Type, Atmin, Atmax)
      CALL wadgdf(Wdmsfl, dptr, Type, Atdef)
      ilen = 240
      CALL wadgva(Wdmsfl, dptr, ilen, Vlen, satval)
      CALL wadghl(Wdmsfl, dptr, Hlen, Hrec, Hpos)
   END IF

   DO i = 1, 6
      Aname(i) = ichar(sanam(i:i))
   END DO
   DO i = 1, 47
      Adesc(i) = ichar(sadesc(i))
   END DO
   DO i = 1, 240
      Avalid(i) = ichar(satval(i))
   END DO

END SUBROUTINE f90_wdsagy_xx


SUBROUTINE f90_getatt(Wdmsfl, Dsn, Init, Saind, Saval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, INTENT(INOUT) :: Init
   INTEGER :: Saind
   INTEGER, DIMENSION(256) :: Saval
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: sapos
   EXTERNAL wdgtat
   !
   ! End of declarations
   !

   !        DLL_EXPORT F90_GETATT

   IF (Init == 1) THEN
      !first time thru
      sapos = 0
      Init = 0
   END IF

   sapos = sapos + 1
   CALL wdgtat(Wdmsfl, Dsn, sapos, Saind, Saval)

END SUBROUTINE f90_getatt


SUBROUTINE f90_wua2id(Wdmsfl, Dsn, Id, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Id
   CHARACTER(*) :: Cval
   EXTERNAL wua2id
   !
   ! End of declarations
   !
   !        dll_export F90_WUA2ID

   CALL wua2id(Wdmsfl, Dsn, Cval, Id)

END SUBROUTINE f90_wua2id


SUBROUTINE f90_wid2ud(Wdflg, Id, Wdmsfl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdflg
   INTEGER :: Id
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   EXTERNAL wid2ud
   !
   ! End of declarations
   !
   !        dll_export F90_WID2UD

   CALL wid2ud(Wdflg, Id, Wdmsfl, Dsn)

END SUBROUTINE f90_wid2ud


SUBROUTINE f90_wddscl(Owdmfl, Odsn, Nwdmfl, Ndsn, Ntype, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Owdmfl
   INTEGER :: Odsn
   INTEGER :: Nwdmfl
   INTEGER :: Ndsn
   INTEGER :: Ntype
   INTEGER :: Retcod
   EXTERNAL wddscl
   !
   ! End of declarations
   !
   !        dll_export F90_WDDSCL

   CALL wddscl(Owdmfl, Odsn, Nwdmfl, Ndsn, Ntype, Retcod)

END SUBROUTINE f90_wddscl


!hspf:hiouci
SUBROUTINE f90_getuci_xx(Rectyp, Key, Iucibf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Rectyp
   INTEGER, INTENT(INOUT) :: Key
   INTEGER, INTENT(OUT), DIMENSION(80) :: Iucibf
   !
   ! Local variable declarations
   !
   INTEGER :: i
   CHARACTER(1), DIMENSION(80) :: ucibuf
   EXTERNAL getuci
   !
   ! End of declarations
   !
   !       Get a record from the uci in memory

   !        dll_export F90_GETUCI_XX

   CALL getuci(Rectyp, Key, ucibuf)

   DO i = 1, 80
      Iucibf(i) = ichar(ucibuf(i))
   END DO

END SUBROUTINE f90_getuci_xx
