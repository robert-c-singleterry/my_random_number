Program test
!
  Use kind_parameters_mod
  Use random_number_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)         :: i
  Integer(KIND=ikind)         :: seed_ikind  = 1234567890_ikind
  Integer(KIND=sikind)        :: seed_sikind = 12345678901234_sikind
!
  Type ( Random_Number_Data ) :: RND
!
  Real(KIND=rkind),  Dimension(5) :: data_rkind,  answer_rkind 
  Real(KIND=srkind), Dimension(5) :: data_srkind, answer_srkind
!
! Set the rkind answers
!                   1 23456789012345
  answer_rkind(1) = 7.53481707476749E-01_rkind
  answer_rkind(2) = 3.54362392393341E-01_rkind
  answer_rkind(3) = 2.26900195526650E-01_rkind
  answer_rkind(4) = 5.82018024409690E-01_rkind
  answer_rkind(5) = 2.29911496965417E-01_rkind
!
! Set the srkind answers
!                    1 234567890123456789012345678901234567890123
  answer_srkind(1) = 3.3923685771722848372587507861691965751900E-01_srkind
  answer_srkind(2) = 4.5341471257052040104870289322307321131000E-01_srkind
  answer_srkind(3) = 3.4770510310980644016533059990142391520300E-01_srkind
  answer_srkind(4) = 1.0141485068675549790105380040867368560100E-01_srkind
  answer_srkind(5) = 2.1107275594630550264704859601056741402400E-01_srkind
!
! Generate rkind pseudo-random numbers
!
  data_rkind(1) = RND%RN ( seed_ikind )
  Do i = 1, 5
     data_rkind(i) = RND%RN()
  End Do
!
! Check the numbers
!
  If ( Any ( absolute_rkind ( data_rkind, answer_rkind ) .gt. 1.0e-15_rkind ) ) Error Stop "RN() Test Failed."
!
! Generate srkind pseudo-random numbers
!
  data_srkind(1) = RND%RN ( seed_sikind )
  Do i = 1, 5
     data_srkind(i) = RND%RNQ()
  End Do
!
! Check the numbers
!
  If ( Any ( absolute_srkind ( data_srkind, answer_srkind ) .gt. 1.0e-35_srkind ) ) Error Stop "RNQ() Test Failed."
!
! Test passed
!
  Print *, 'Test passed.'
!
Contains
!
  elemental function absolute_rkind ( val, expect ) result ( re )
    implicit none
    real(KIND=rkind), intent(in) :: val, expect
    real(KIND=rkind)             :: re
    re = abs ( val - expect ) / expect
  end function absolute_rkind
!
  elemental function absolute_srkind ( val, expect ) result ( re )
    implicit none
    real(KIND=srkind), intent(in) :: val, expect
    real(KIND=srkind)             :: re
    re = abs ( val - expect ) / expect
  end function absolute_srkind
!
End Program test
