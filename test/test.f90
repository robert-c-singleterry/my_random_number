Program test
!
  Use kind_parameters_mod
  Use random_number_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)         :: i
  Type ( Random_Number_Data ) :: RND
!
  Real(KIND=rkind), Dimension(5) :: data, answer = [ 0.999982652765240_rkind, &
                                                     0.176318642491523_rkind, &
                                                     0.885160268478373_rkind, &
                                                     0.857388688550813_rkind, &
                                                     0.453629237967036_rkind  &
                                                   ]
!
! Generate psudo-random numbers
!
  Do i = 1, 5
     data(i) = RND%RN()
  End Do
!
! Check the numbers
!
  If ( Any ( absolute ( data, answer ) .gt. 1.0e-13_rkind ) ) Then
     Error Stop "Test Failed."
  End If
!
! Test passed
!
  Print *, 'Test passed.'
!
Contains
!
  elemental function absolute ( val, expect ) result ( re )
    implicit none
    real(KIND=rkind), intent(in) :: val, expect
    real(KIND=rkind)             :: re
    re = abs ( val - expect ) / expect
  end function absolute
!
End Program test
