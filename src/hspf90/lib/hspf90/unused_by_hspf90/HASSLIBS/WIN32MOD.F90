MODULE win32
   USE iso_c_binding
   IMPLICIT NONE(TYPE, EXTERNAL)

   PUBLIC overlapped_t
   TYPE, BIND(c) :: overlapped_t
      TYPE(c_ptr) :: internal
      TYPE(c_ptr) :: internalhigh
      TYPE(c_ptr) :: pointer ! Union with DWORD Offset; DWORD OffsetHigh
      INTEGER(KIND=c_intptr_t) :: hevent
   END TYPE overlapped_t

   PUBLIC getstdhandle
   INTERFACE
      FUNCTION getstdhandle(nstdhandle) BIND(c, name="GetStdHandle")
         USE iso_c_binding
         IMPLICIT NONE(TYPE, EXTERNAL)
         INTEGER(KIND=c_intptr_t) :: getstdhandle
         INTEGER(KIND=c_long), VALUE :: nstdhandle
      END FUNCTION getstdhandle
   END INTERFACE

   ! Possible values for nStdHandle
   INTEGER(KIND=c_long), PARAMETER, PUBLIC :: STD_INPUT_HANDLE = -10
   INTEGER(KIND=c_long), PARAMETER, PUBLIC :: STD_OUTPUT_HANDLE = -11
   INTEGER(KIND=c_long), PARAMETER, PUBLIC :: STD_ERROR_HANDLE = -12

   PUBLIC peeknamedpipe
   INTERFACE
      FUNCTION peeknamedpipe(hnamedpipe, lpbuffer, nbuffersize, lpbytesread, lptotalbytesavail, &
            & lpbytesleftthismessage) BIND(c, name="PeekNamedPipe")
         USE iso_c_binding
         IMPLICIT NONE(TYPE, EXTERNAL)
         !DEC$ ATTRIBUTES STDCALL :: PeekNamedPipe
         INTEGER(KIND=c_long) :: peeknamedpipe
         INTEGER(KIND=c_intptr_t), INTENT(IN), VALUE :: hnamedpipe
         CHARACTER(KIND=c_char), INTENT(OUT) :: lpbuffer(*)
         INTEGER(KIND=c_int32_t), INTENT(IN) :: nbuffersize
         INTEGER(KIND=c_long), INTENT(OUT) :: lpbytesread
         INTEGER(KIND=c_long), INTENT(OUT) :: lptotalbytesavail
         INTEGER(KIND=c_long), INTENT(OUT) :: lpbytesleftthismessage
      END FUNCTION peeknamedpipe
   END INTERFACE

   PUBLIC writefile
   INTERFACE
      INTEGER(KIND=c_long) FUNCTION writefile(hfile, lpbuffer, nnumberofbytestowrite, &
            & lpnumberofbyteswritten, lpoverlapped)BIND(c, name="WriteFile")

         USE iso_c_binding
         IMPORT overlapped_t
         IMPLICIT NONE(TYPE, EXTERNAL)
         !DEC$ ATTRIBUTES STDCALL :: WriteFile
         INTEGER(KIND=c_intptr_t), VALUE :: hfile
         CHARACTER(KIND=c_char) :: lpbuffer(*)
         INTEGER(KIND=c_long), VALUE :: nnumberofbytestowrite
         INTEGER(KIND=c_long) :: lpnumberofbyteswritten
         TYPE(overlapped_t) :: lpoverlapped
      END FUNCTION writefile
   END INTERFACE

   PUBLIC readfile
   INTERFACE
      INTEGER(KIND=c_long) FUNCTION readfile(hfile, lpbuffer, nnumberofbytestoread, &
            & lpnumberofbytesread, lpoverlapped)BIND(c, name="ReadFile")

         USE iso_c_binding
         IMPORT overlapped_t
         IMPLICIT NONE(TYPE, EXTERNAL)
         !DEC$ ATTRIBUTES STDCALL :: ReadFile
         INTEGER(KIND=c_intptr_t), VALUE :: hfile
         CHARACTER(KIND=c_char) :: lpbuffer(*)
         INTEGER(KIND=c_long), VALUE :: nnumberofbytestoread
         INTEGER(KIND=c_long) :: lpnumberofbytesread
         TYPE(overlapped_t) :: lpoverlapped
      END FUNCTION readfile
   END INTERFACE
END MODULE win32
