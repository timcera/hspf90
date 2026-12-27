MODULE hec_zdsscz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     DSS Character common block
   CHARACTER(10) :: cdss
   CHARACTER(10) :: ctime
   CHARACTER(10) :: cdate
   CHARACTER(10) :: cprog
   CHARACTER(10) :: cvers
   CHARACTER(86) :: ckpath
   CHARACTER(12) :: csize
   CHARACTER(12) :: cfdate
   CHARACTER(12) :: crntag
   CHARACTER(12) :: ctag

   !     ---------------------------------------
   DATA CVers/"6-GY    "/

   DATA CProg/"Undefi"/

   DATA CTag/" "/

   DATA CRntag/" "/

   DATA CKpath/" "/

END MODULE hec_zdsscz_state
