! Defines the name of the message file

SUBROUTINE get_hspf_msg_file(Hmsnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(256), INTENT(OUT) :: Hmsnam
   !
   ! Local variable declarations
   !
   CHARACTER(256) :: argpath, basedir, condaprefix, cwd
   LOGICAL :: exists
   INTEGER :: lbasdir
   !
   ! End of declarations
   !

   CALL get_environment_variable("HSPF_PATH_PREFIX", Hmsnam)

   IF (len_trim(Hmsnam) > 0) THEN
      Hmsnam = trim(Hmsnam) // "/share/hspf90/hspfmsg.wdm"
      INQUIRE(FILE=Hmsnam, EXIST=exists)
      IF (exists) THEN
         WRITE(*, *) "HSPF message file found: ", Hmsnam
         RETURN
      END IF
   END IF

   CALL get_environment_variable("CONDA_PREFIX", condaprefix)

   IF (len_trim(condaprefix) > 0) THEN
      Hmsnam = trim(condaprefix) // "/share/hspf90/hspfmsg.wdm"
      INQUIRE(FILE=Hmsnam, EXIST=exists)
      IF (exists) THEN
         WRITE(*, *) "HSPF message file found: ", Hmsnam
         RETURN
      END IF
   END IF

   CALL get_command_argument(0, argpath)

   lbasdir = index(argpath, "/", back=.TRUE.)
   basedir = trim(argpath(1:lbasdir))

   ! Check for the message file in the share directory.
   ! This will probably only work on Windows.
   Hmsnam = trim(basedir) // "/share/hspf90/hspfmsg.wdm"
   INQUIRE(FILE=Hmsnam, EXIST=exists)
   IF (exists) THEN
      WRITE(*, *) "HSPF message file found: ", Hmsnam
      RETURN
   END IF

   ! Check for the message file in the executable directory.
   ! This will probably only work on Windows.
   Hmsnam = trim(basedir) // "/hspfmsg.wdm"
   INQUIRE(FILE=Hmsnam, EXIST=exists)
   IF (exists) THEN
      WRITE(*, *) "HSPF message file found: ", Hmsnam
      RETURN
   END IF

   CALL getcwd(cwd)
   IF (cwd(1:1) == "/" .AND. lbasdir > 0) THEN
      ! BASEDIR is a relative path from CWD on Linux or Mac,
      ! if "hspf" is not in the PATH.
      Hmsnam = trim(cwd) // trim(basedir) // "/share/hspf90/hspfmsg.wdm"
      INQUIRE(FILE=Hmsnam, EXIST=exists)
      IF (exists) THEN
         WRITE(*, *) "HSPF message file found: ", Hmsnam
         RETURN
      END IF
   END IF

   WRITE(*, *) "WARNING: HSPF message file not found"
   WRITE(*, *) "The hspfmsg.wdm file is searched for in this order:"
   WRITE(*, *) "   * HSPF_PATH_PREFIX environment variable"
   WRITE(*, *) "     ${HSPF_PATH_PREFIX}/share/hspf90/hspfmsg.wdm"
   WRITE(*, *) "   * CONDA_PREFIX environment variable"
   WRITE(*, *) "     ${CONDA_PREFIX}/share/hspf90/hspfmsg.wdm"
   WRITE(*, *) "   * in the same directory as hspf executable"
   WRITE(*, *) "   * or ../share/hspf90/hspfmsg.wdm relative to the directory"
   WRITE(*, *) "     containing the hspf executable"
END SUBROUTINE get_hspf_msg_file
