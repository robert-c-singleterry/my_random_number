Program test
!
  Use kind_parameters_mod
  Use random_number_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)             :: i, N, cnt, cnt_max = 100000000
  Integer(KIND=ikind)             :: seed_ikind      = 1234567890_ikind
  Integer(KIND=sikind)            :: SN, seed_sikind = 1234567890_sikind
!
  Real(KIND=rkind)                ::  X,  Y,  X2,  XY,  M,  B,  R,  tol=1.0e-11_rkind
  Real(KIND=srkind)               :: SX, SY, SX2, SXY, SM, SB, SR, stol=1.0e-11_srkind
  Real(KIND=rkind),  Dimension(5) :: data_rkind,  answer_rkind 
  Real(KIND=srkind), Dimension(5) :: data_srkind, answer_srkind
!
  Logical                         :: debug = .false.
!
  Type ( Random_Number_Data )     :: RND
!
! Set the rkind answers
!                   1 234567890123456
  answer_rkind(1) = 1.204852398642260E-01_rkind
  answer_rkind(2) = 9.278462711033405E-01_rkind
  answer_rkind(3) = 2.801784910998196E-01_rkind
  answer_rkind(4) = 1.087435458423524E-01_rkind
  answer_rkind(5) = 8.863122999844418E-01_rkind
!
! Set the srkind answers
!                    1 2345678901234567890123456789012345678
  answer_srkind(1) = 1.0346803442784647846997385965367482051E-01_srkind
  answer_srkind(2) = 8.9499350039561985592423414233251582998E-01_srkind
  answer_srkind(3) = 7.2371180273479670793788129210496737168E-01_srkind
  answer_srkind(4) = 7.9923023980002891866528000886270415793E-01_srkind
  answer_srkind(5) = 6.8247573096893839688933735764679366325E-01_srkind
!
! Generate rkind pseudo-random numbers
!
  data_rkind(1) = RND%RN ( Seed=seed_ikind, debug=debug )
  If ( RND%get_RN_Init() ) Then
     Do i = 1, 5
        data_rkind(i) = RND%RN ( debug=debug )
!print '(a,i1,a,1pe22.16,a)', '  answer_rkind(',i,') = ',data_rkind(i),'_rkind'
     End Do
  Else
     Error Stop "rkind Random number generator not initialized"
  End If
!
! Check the numbers
!
  If ( Any ( absolute_rkind ( data_rkind, answer_rkind ) .gt. 1.0e-15_rkind ) ) Error Stop "RN() Test Failed."
!
! Generate srkind pseudo-random numbers
!
  data_srkind(1) = RND%RNQ ( Seed=seed_sikind, debug=debug )
  If ( RND%get_RN_Init() ) Then
     Do i = 1, 5
        data_srkind(i) = RND%RNQ ( debug=debug )
!print '(a,i1,a,1pe43.37,a)', '  answer_srkind(',i,') = ',data_srkind(i),'_srkind'
     End Do
  Else
     Error Stop "srkind Random number generator not initialized"
  End If
!
! Check the numbers
!
  If ( Any ( absolute_srkind ( data_srkind, answer_srkind ) .gt. 1.0e-36_srkind ) ) Error Stop "RNQ() Test Failed."
!
! Generate rkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!
  N = 1_ikind
  R = RND%RN ( Seed=seed_ikind, debug=debug )
  R = RND%RN ( debug=debug )
  cnt = 1_ikind
  X  = 0.0_rkind
  Y  = 0.0_rkind
  X2 = 0.0_rkind
  XY = 0.0_rkind
  Do
     X  = X  + ( Real(N,rkind)                 )
     Y  = Y  + (      R                        )
     X2 = X2 + ( Real(N,rkind) * Real(N,rkind) )
     XY = XY + ( Real(N,rkind) *      R        )
     M  = ( Real(N,rkind)*XY - X*Y ) / ( Real(N,rkind)*X2 - X*X )
     B  = ( Y - M*X ) / Real(N,rkind)
     If ( ( abs(M) .lt. tol )  .and.  ( abs(B-0.5_rkind) .lt. tol ) ) Then
        Write ( *, '(2(a,1pe14.7),a,i10)' ) ' rkind random number correlation converged to ', tol, ' for m and converged to ', tol, ' for b at N = ', N
        Exit
     Else
        N = N + 1_ikind
        R = RND%RN ( debug=debug )
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', m, b
           Exit
        End If
     End If
  End Do
!
! Generate srkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!
  SN = 1_sikind
  SR = RND%RNQ ( Seed=seed_sikind, debug=debug )
  SR = RND%RNQ ( debug=debug )
  cnt = 1_ikind
  SX  = 0.0_rkind
  SY  = 0.0_rkind
  SX2 = 0.0_rkind
  SXY = 0.0_rkind
  Do
     SX  = SX  + ( Real(SN,srkind)                   )
     SY  = SY  + (      SR                           )
     SX2 = SX2 + ( Real(SN,srkind) * Real(SN,srkind) )
     SXY = SXY + ( Real(SN,srkind) *      SR         )
     SM  = ( Real(SN,srkind)*SXY - SX*SY ) / ( Real(SN,srkind)*SX2 - SX*SX )
     SB  = ( SY - SM*SX ) / Real(SN,srkind)
     If ( ( abs(SM) .lt. stol )  .and.  ( abs(SB-0.5_srkind) .lt. stol ) ) Then
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'srkind random number correlation converged to ', stol, ' for m and converged to ', stol, ' for b at N = ', SN
        Exit
     Else
        SN = SN + 1_sikind
        SR = RND%RNQ ( debug=debug )
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', sm, sb
           Exit
        End If
     End If
  End Do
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
