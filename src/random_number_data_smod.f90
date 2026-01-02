Submodule ( random_number_data_mod ) random_number_data_smod
!
  Implicit None
!
Contains
!
  Module Procedure RN
!
     Real(KIND=rkind)    :: t1, t2, t3, t4, x1, x2, z
!
! If the first time called, initialize values
!   a1, a2, r23, r46, t23, and t46
!
     If ( RND%init ) Then
        Call RND%RN_Init ( )
        RND%init = .false.
     End If
!
     If      ( RND%x .eq. 0.0_rkind ) Then
        RND%x = xz
     Else If ( RND%x .gt. xmax      ) Then
        RND%x = xmax - 1.0_rkind
     Else If ( RND%x .lt. 0.0_rkind ) Then
        RND%x = - RND%x
     End If
!
     x1    = real ( int ( RND%r23 * RND%x, kind=sikind ), kind=rkind )
     x2    = RND%x - ( RND%t23 * x1 )
!
     t1    = ( RND%a1 * x2 ) + ( RND%a2 * x1 )
     t2    = real ( int ( RND%r23 * t1, kind=sikind ), kind=rkind )
     z     = t1 - ( RND%t23 * t2 )
!
     t3    = ( RND%t23 * z ) + ( RND%a2 * x2 )
     t4    = real ( int ( RND%r46 * t3, kind=sikind ), kind=rkind )
     RND%x = t3 - ( RND%t46 * t4 )
!
     r     = RND%r46 * RND%x
!
  End Procedure RN
!
  Module Procedure RN_Init
!
    Integer(KIND=ikind) :: i
!
    RND%r23 = 1.0_rkind
    RND%r46 = 1.0_rkind
    RND%t23 = 1.0_rkind
    RND%t46 = 1.0_rkind
!
    Do i = 1, 23
       RND%r23 = 0.5_rkind * RND%r23
       RND%t23 = 2.0_rkind * RND%t23
    End Do
!
    Do i = 1, 46
       RND%r46 = 0.5_rkind * RND%r46
       RND%t46 = 2.0_rkind * RND%t46
    End Do
!
    RND%a1 = real ( int ( RND%r23 * a, kind=ikind ), kind=rkind )
    RND%a2 = a - ( RND%t23 * RND%a1 )
!
  End Procedure RN_Init
!
End Submodule random_number_data_smod
