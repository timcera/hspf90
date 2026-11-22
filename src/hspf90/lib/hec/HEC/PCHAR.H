! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

integer, parameter :: imxmcp = 100, ifunln = 50, maxchr = 200, maxfun = 40

character(maxchr) :: c133
character(maxchr) :: clbufm(imxmcp + 2)
character(maxchr) :: cline, ckblin, clinsv
character(1) :: cfunct(maxfun)*(ifunln), ckey(maxfun)
character(4) :: cspl
character(60) :: cpromt

common/pchar/clbufm, ckey, cfunct, cline, cspl, c133, cpromt, clinsv, ckblin

! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
