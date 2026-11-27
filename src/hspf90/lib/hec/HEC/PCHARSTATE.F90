MODULE hec_pchar_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   INTEGER, PARAMETER :: imxmcp = 100, ifunln = 50, maxchr = 200, maxfun = 40

   CHARACTER(maxchr) :: c133
   CHARACTER(maxchr) :: clbufm(imxmcp + 2)
   CHARACTER(maxchr) :: cline, ckblin, clinsv
   CHARACTER(ifunln) :: cfunct(maxfun)
   CHARACTER(1) :: ckey(maxfun)
   CHARACTER(4) :: cspl
   CHARACTER(60) :: cpromt

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA CPromt/"E>                                                          "/

   DATA CSpl/"! -^"/

END MODULE hec_pchar_state
