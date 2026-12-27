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

   CALL get_hspf_executable_path()

   lbasdir = max(index(argpath, "/", back=.TRUE.), index(argpath, achar(92), back=.TRUE.))
   basedir = ""
   IF (lbasdir > 0) THEN
      basedir = argpath(1:lbasdir)
      Hmsnam = trim(basedir) // "../share/hspf90/hspfmsg.wdm"
      INQUIRE(FILE=Hmsnam, EXIST=exists)
      IF (exists) THEN
         WRITE(*, *) "HSPF message file found: ", Hmsnam
         RETURN
      END IF
   END IF

   ! Check for the message file in the share directory.
   ! This will probably only work on Windows.
   Hmsnam = trim(basedir) // "/share/hspf90/hspfmsg.wdm"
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

   ! Check for the message file in the executable directory.
   ! This will probably only work on Windows.
   Hmsnam = trim(basedir) // "/hspfmsg.wdm"
   INQUIRE(FILE=Hmsnam, EXIST=exists)
   IF (exists) THEN
      WRITE(*, *) "HSPF message file found: ", Hmsnam
      RETURN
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
CONTAINS

SUBROUTINE get_hspf_executable_path()
  USE, INTRINSIC :: iso_c_binding, ONLY: c_char, c_int, c_intptr_t, c_null_char, &
                                         c_null_ptr, c_ptr, c_size_t
   IMPLICIT NONE(TYPE, EXTERNAL)
   CHARACTER(KIND=c_char) :: buffer(4096)
   INTEGER :: i, path_length, status
#if defined(HSPF_PLATFORM_WINDOWS)
   INTERFACE
      FUNCTION system_executable_path(module_handle, name, size) &
         BIND(C, NAME="GetModuleFileNameA") RESULT(length)
         IMPORT :: c_char, c_int, c_ptr
         IMPLICIT NONE(TYPE, EXTERNAL)
         TYPE(c_ptr), VALUE :: module_handle
         CHARACTER(KIND=c_char), INTENT(OUT) :: name(4096)
         INTEGER(c_int), VALUE :: size
         INTEGER(c_int) :: length
      END FUNCTION system_executable_path
   END INTERFACE
#elif defined(HSPF_PLATFORM_MACOS)
   INTERFACE
      FUNCTION system_executable_path(name, size) &
         BIND(C, NAME="_NSGetExecutablePath") RESULT(status)
         IMPORT :: c_char, c_int
         IMPLICIT NONE(TYPE, EXTERNAL)
         CHARACTER(KIND=c_char), INTENT(OUT) :: name(4096)
         INTEGER(c_int), INTENT(INOUT) :: size
         INTEGER(c_int) :: status
      END FUNCTION system_executable_path
   END INTERFACE
   INTEGER(c_int) :: buffer_size
#elif defined(HSPF_PLATFORM_LINUX)
   INTERFACE
      FUNCTION system_executable_path(link, name, size) BIND(C, NAME="readlink") RESULT(length)
         IMPORT :: c_char, c_intptr_t, c_size_t
         IMPLICIT NONE(TYPE, EXTERNAL)
         CHARACTER(KIND=c_char), INTENT(IN) :: link(15)
         CHARACTER(KIND=c_char), INTENT(OUT) :: name(4096)
         INTEGER(c_size_t), VALUE :: size
         INTEGER(c_intptr_t) :: length
      END FUNCTION system_executable_path
   END INTERFACE
#endif

   path_length = 0
#if defined(HSPF_PLATFORM_WINDOWS)
   path_length = system_executable_path(c_null_ptr, buffer, int(size(buffer), c_int))
   IF (path_length >= size(buffer)) path_length = 0
#elif defined(HSPF_PLATFORM_MACOS)
   buffer_size = size(buffer)
   status = system_executable_path(buffer, buffer_size)
   IF (status == 0) THEN
      DO i = 1, size(buffer)
         IF (buffer(i) == c_null_char) EXIT
         path_length = path_length + 1
      END DO
   END IF
#elif defined(HSPF_PLATFORM_LINUX)
   path_length = int(system_executable_path(c_char_"/proc/self/exe" // c_null_char, &
                                          buffer, int(size(buffer), c_size_t)))
   IF (path_length >= size(buffer)) path_length = 0
#endif

   argpath = ""
   IF (path_length > 0 .AND. path_length <= len(argpath)) THEN
      DO i = 1, path_length
         argpath(i:i) = achar(iachar(buffer(i)))
      END DO
   ELSE
      WRITE(*, *) "WARNING: unable to determine the executable path; using command argument"
      CALL get_command_argument(0, argpath, status=status)
      IF (status /= 0) WRITE(*, *) "WARNING: executable path is unavailable or too long"
   END IF
END SUBROUTINE get_hspf_executable_path
END SUBROUTINE get_hspf_msg_file
