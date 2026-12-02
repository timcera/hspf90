SUBROUTINE pttach(Iunit, Ckey, Cdef, Contrl, Cstr, Istat)
   USE hec_pfiles_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     --- This routine allows the the PREAD utility to use the
   !         command line parameters without opening the actual
   !         files associated with them.

   !ADD C.PFILES

   INTEGER, INTENT(IN) :: Iunit
   INTEGER, INTENT(INOUT) :: Istat
   CHARACTER(LEN=1) :: Ckey*(*), Cdef*(*), Contrl*(*), Cstr*(*)
   CHARACTER(LEN=6) :: ctrl

   EXTERNAL attach

   ENTRY pattch(Iunit, Ckey, Cdef, Contrl, Cstr, Istat)

   LPatt = .TRUE.
   ctrl = "NOP"
   IF (Ckey(1:3) == "SCR") THEN
      ISct = Iunit
      ctrl = " "
   ELSE IF (Ckey(1:3) == "FUN") THEN
      IFun = Iunit
   ELSE IF (Ckey(1:3) == "MAC") THEN
      IMac = Iunit
   ELSE IF (Ckey(1:3) == "MEN") THEN
      IMen = Iunit
   ELSE IF (Ckey(1:3) == "LOG") THEN
      ILog = Iunit
   ELSE IF (Ckey(1:3) == "SCN") THEN
      IScn = Iunit
   ELSE
      ctrl = Contrl
   END IF
   CALL attach(Iunit, Ckey, Cdef, ctrl, Cstr, Istat)
   IF (Ckey(1:3) == "SCR") THEN
      CSctfl = Cstr
   ELSE IF (Ckey(1:3) == "FUN") THEN
      CFunfl = Cstr
   ELSE IF (Ckey(1:3) == "MAC") THEN
      CMacfl = Cstr
   ELSE IF (Ckey(1:3) == "MEN") THEN
      CMenfl = Cstr
   ELSE IF (Ckey(1:3) == "LOG") THEN
      CLogfl = Cstr
   ELSE IF (Ckey(1:3) == "SCN") THEN
      CScnfl = Cstr
   END IF
END SUBROUTINE pttach
