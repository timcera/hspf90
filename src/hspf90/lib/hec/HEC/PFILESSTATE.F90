MODULE hec_pfiles_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   CHARACTER(20) :: csctfl, cfunfl, cmacfl, cmenfl, clogfl, cscnfl, chlpfl
   LOGICAL :: lmacop, lpatt, lkeyb
   INTEGER :: isct, ifun, imac, imen, ilog, iscn, ihlp

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA ISct, IFun, IMac, IMen, ILog, IScn, IHlp/7* -1/

   DATA CHlpfl/"PRDMES.HLP"/

   DATA LMacop/.FALSE./

   DATA LPatt/.FALSE./

END MODULE hec_pfiles_state
