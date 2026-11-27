MODULE hec_pint_state
   USE hec_pchar_state, ONLY: imxmcp, &
         maxchr
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   INTEGER :: inwds, inchr, ilinep, nf, ibf(20), ilf(20), idt(20), &
         ipt(20), imacp, nkey, imatch, jump, ikey(50), npromt, imxnch, itbl(128), iscrn

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA IMacp/IMXMCP/

   DATA INwds, INchr/33, 132/

   DATA IMxnch/MAXCHR/

   DATA NPromt/3/

   DATA JUmp/0/

END MODULE hec_pint_state
