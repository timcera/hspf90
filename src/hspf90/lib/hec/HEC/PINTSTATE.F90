MODULE hec_pint_state
   USE hec_pchar_state, ONLY: imxmcp, &
         maxchr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   INTEGER :: inwds, inchr, ilinep, nf, ibf(20), ilf(20), idt(20), &
         ipt(20), imacp, nkey, imatch, jump, ikey(50), npromt, imxnch, itbl(128), iscrn

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA IMacp/IMXMCP/

   DATA INwds, INchr/33, 132/

   DATA IMxnch/MAXCHR/

   DATA NPromt/3/

   DATA JUmp/0/

   PUBLIC :: &
         imxmcp, maxchr, inchr, ilinep, nf, ibf, ilf, idt, ipt, imacp, nkey, imatch, jump, &
         ikey, npromt, itbl, iscrn
END MODULE hec_pint_state
