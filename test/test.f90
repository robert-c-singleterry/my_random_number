Program test
!
  Use kind_parameters_mod
  Use random_number_data_mod
!
  Implicit None
!                                                                     +2147483647_ikind
  Integer(KIND=ikind)                          :: i, N, cnt, cnt_max =  100000000
  Integer(KIND=ikind)                          ::     seed_ikind  = 1234567890_ikind
  Integer(KIND=sikind)                         :: SN, seed_sikind = 1234567890_sikind
!
  Real(KIND=rkind)                             ::  X,  Y,  X2,  XY,  M,  B,  R,  tol=1.0e-11_rkind
  Real(KIND=srkind)                            :: SX, SY, SX2, SXY, SM, SB, SR, stol=1.0e-11_srkind
  Real(KIND=rkind),  Allocatable, Dimension(:) :: Ndata_rkind
  Real(KIND=srkind), Allocatable, Dimension(:) :: Ndata_srkind
  Real(KIND=rkind),               Dimension(5) :: data_rkind,  answer_rkind,  panswer_rkind
  Real(KIND=srkind),              Dimension(5) :: data_srkind, answer_srkind, panswer_srkind
!
  Logical                                      :: debug = .false., print_out=.false.
!
  Type ( Random_Number_Data )                  :: RND
!
!****************************************************************************************************
! Set the rkind answers for impure
!****************************************************************************************************
!                   1 2345678901234567
  answer_rkind(1) = 3.9999999999999997E-01_rkind
  answer_rkind(2) = 1.2048523986422600E-01_rkind
  answer_rkind(3) = 9.2784627110334050E-01_rkind
  answer_rkind(4) = 2.8017849109981957E-01_rkind
  answer_rkind(5) = 1.0874354584235237E-01_rkind
!
!****************************************************************************************************
! Set the srkind answers for impure 
!****************************************************************************************************
!                    1 2345678901234567890123456789012345678
  answer_srkind(1) = 3.9999999999999995559107901499374055936E-01_srkind
  answer_srkind(2) = 1.2048523986422600367931943934630030332E-01_srkind
  answer_srkind(3) = 9.2784627110334049502851873107328571189E-01_srkind
  answer_srkind(4) = 2.8017849109981954660347670536197190787E-01_srkind
  answer_srkind(5) = 1.0874354584235236362216812570662926685E-01_srkind
!
!****************************************************************************************************
! Set the rkind answers for pure
!****************************************************************************************************
!                    1 2345678901234567
  panswer_rkind(1) = 5.2007155062077204E-01_rkind
  panswer_rkind(2) = 8.8025326942287610E-02_rkind
  panswer_rkind(3) = 1.2676882019414668E-01_rkind
  panswer_rkind(4) = 3.5228602275920301E-01_rkind
  panswer_rkind(5) = 4.4387994891547866E-01_rkind
!
!****************************************************************************************************
! Set the srkind answers for pure 
!****************************************************************************************************
!                     1 2345678901234567890123456789012345678
  panswer_srkind(1) = 5.2007155062077207530238709601642127481E-01_srkind
  panswer_srkind(2) = 8.8025326942287606930301729092357294531E-02_srkind
  panswer_srkind(3) = 1.2676882019414666440740293484650131299E-01_srkind
  panswer_srkind(4) = 3.5228602275920303579636969829511972355E-01_srkind
  panswer_srkind(5) = 4.4387994891547868420431724760689612416E-01_srkind
!
!****************************************************************************************************
! Allocate memory
!****************************************************************************************************
!
  Allocate ( Ndata_rkind (cnt_max) )
  Allocate ( Ndata_srkind(cnt_max) )
!
!****************************************************************************************************
! Generate impure rkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing  rkind 5 impure random numbers'
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for RN()"
!
  Do i = 1, 5
     data_rkind(i) = RND%RN ( debug=debug )
!print '(a,i1,a,1pe22.16,a)', '  answer_rkind(',i,') = ', data_rkind(i), '_rkind'
  End Do
!
  If ( Any ( absolute_rkind ( data_rkind, answer_rkind ) .gt. 1.0e-16_rkind ) ) Error Stop "5 RN() Test Failed."
!
!****************************************************************************************************
! Generate impure rkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing  rkind 5 impure random numbers with N=5'
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for RN()"
!
  data_rkind = RND%RN ( 5_ikind )
  If ( print_out ) print '(a,i1,a,1pe22.16,a)', ( '  answer_rkind(',i,') = ', data_rkind(i), '_rkind', i=1,5 )
!
  If ( Any ( absolute_rkind ( data_rkind, answer_rkind ) .gt. 1.0e-16_rkind ) ) Error Stop "N=5 RN() Test Failed."
!
!****************************************************************************************************
! Generate impure srkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing srkind 5 impure random numbers'
!
  If ( .not. RND%set_Seed ( Seed_sikind ) ) Error Stop "set_Seed failed for RNQ()"
!
  Do i = 1, 5
     data_srkind(i) = RND%RNQ ( debug=debug )
     If ( print_out ) print '(a,i1,a,1pe43.37,a)', '  answer_srkind(',i,') = ', data_srkind(i), '_srkind'
  End Do
!
  If ( Any ( absolute_srkind ( data_srkind, answer_srkind ) .gt. 1.0e-37_srkind ) ) Error Stop "5 RNQ() Test Failed."
!
!****************************************************************************************************
! Generate impure srkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing srkind 5 impure random numbers with N=5'
!
  If ( .not. RND%set_Seed ( Seed_sikind ) ) Error Stop "set_Seed failed for RNQ()"
!
  data_srkind = RND%RNQ ( 5_sikind, debug=debug )
  If ( print_out ) print '(a,i1,a,1pe43.37,a)', ( '  answer_srkind(',i,') = ', data_srkind(i), '_srkind', i=1,5 )
!
  If ( Any ( absolute_srkind ( data_srkind, answer_srkind ) .gt. 1.0e-37_srkind ) ) Error Stop "N=5 RNQ() Test Failed."
!
!****************************************************************************************************
! Generate pure rkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing  rkind 5   pure random numbers'
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for PRN()"
!
  Do i = 1, 5
     data_rkind(i) = RND%PRN ( i )
     If ( print_out ) print '(a,i1,a,1pe22.16,a)', '  answer_rkind(',i,') = ', data_rkind(i), '_rkind'
  End Do
!
  If ( Any ( absolute_rkind ( data_rkind, panswer_rkind ) .gt. 1.0e-16_rkind ) ) Error Stop "5 PRN() Test Failed."
!
!****************************************************************************************************
! Generate pure rkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing  rkind 5   pure random numbers with N=5'
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for PRN()"
!
  data_rkind = RND%PRN ( 5_ikind, 1_ikind )
  If ( print_out ) print '(a,i1,a,1pe22.16,a)', ( '  answer_rkind(',i,') = ', data_rkind(i), '_rkind', i=1,5 )
!
  If ( Any ( absolute_rkind ( data_rkind, panswer_rkind ) .gt. 1.0e-16_rkind ) ) Error Stop "N=5 PRN() Test Failed."
!
!****************************************************************************************************
! Generate impure srkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing srkind 5   pure random numbers'
!
  If ( .not. RND%set_Seed ( Seed_sikind ) ) Error Stop "set_Seed failed for PRNQ()"
!
  Do i = 1, 5
     data_srkind(i) = RND%PRNQ ( Int(i,sikind) )
     If ( print_out ) print '(a,i1,a,1pe43.37,a)', '  answer_srkind(',i,') = ', data_srkind(i), '_srkind'
  End Do
!
  If ( Any ( absolute_srkind ( data_srkind, panswer_srkind ) .gt. 1.0e-37_srkind ) ) Error Stop "5 PRNQ() Test Failed."
!
!****************************************************************************************************
! Generate impure srkind pseudo-random numbers
!****************************************************************************************************
!
  Write ( *, '(a)' ) 'Performing srkind 5   pure random numbers with N=5'
!
  If ( .not. RND%set_Seed ( Seed_sikind ) ) Error Stop "set_Seed failed for PRNQ()"
!
  data_srkind = RND%PRNQ ( 5_sikind, 1_sikind )
  If ( print_out ) print '(a,i1,a,1pe43.37,a)', ( '  answer_srkind(',i,') = ', data_srkind(i), '_srkind', i=1,5 )
!
  If ( Any ( absolute_srkind ( data_srkind, panswer_srkind ) .gt. 1.0e-37_srkind ) ) Error Stop "N=5 PRNQ() Test Failed."
!
!****************************************************************************************************
! Generate rkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for RN() slope/intercept"
!
  N = 1_ikind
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N=1  rkind impure random number correlation converged to ', tol, ' for m and converged to ', tol, ' for b at N = ', N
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
!****************************************************************************************************
! Generate rkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for RN() slope/intercept with N=cnt_max"
!
  Ndata_rkind = RND%RN ( cnt_max, debug=debug )
!
  N = 1_ikind
  R = Ndata_rkind(N)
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N>1  rkind impure random number correlation converged to ', tol, ' for m and converged to ', tol, ' for b at N = ', N
        Exit
     Else
        N = N + 1_ikind
        R = Ndata_rkind(N)
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', m, b
           Exit
        End If
     End If
  End Do
!
!****************************************************************************************************
! Generate srkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for RNQ() slope/intercept"
!
  SN = 1_sikind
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N=1 srkind impure random number correlation converged to ', stol, ' for m and converged to ', stol, ' for b at N = ', SN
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
!****************************************************************************************************
! Generate srkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for RNQ() slope/intercept for N=cnt_max"
!
  Ndata_srkind = RND%RNQ ( Int(cnt_max,sikind), debug=debug )
!
  SN = 1_sikind
  SR = Ndata_srkind(SN)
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N>1 srkind impure random number correlation converged to ', stol, ' for m and converged to ', stol, ' for b at N = ', SN
        Exit
     Else
        SN = SN + 1_sikind
        SR = Ndata_srkind(SN)
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', sm, sb
           Exit
        End If
     End If
  End Do
!
!****************************************************************************************************
! Generate rkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for PRN() slope/intercept"
!
  N = 1_ikind
  R = RND%PRN ( N )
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N=1  rkind   pure random number correlation converged to ', tol, ' for m and converged to ', tol, ' for b at N = ', N
        Exit
     Else
        N = N + 1_ikind
        R = RND%PRN ( N )
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', m, b
           Exit
        End If
     End If
  End Do
!
!****************************************************************************************************
! Generate rkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_ikind ) ) Error Stop "set_Seed failed for PRN() slope/intercept with N=cnt_max"
!
  Ndata_rkind = RND%PRN ( cnt_max, 1_ikind )
!
  N = 1_ikind
  R = Ndata_rkind(N)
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N>1  rkind   pure random number correlation converged to ', tol, ' for m and converged to ', tol, ' for b at N = ', N
        Exit
     Else
        N = N + 1_ikind
        R = Ndata_rkind(N)
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', m, b
           Exit
        End If
     End If
  End Do
!
!****************************************************************************************************
! Generate srkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_sikind ) ) Error Stop "set_Seed failed for PRNQ() slope/intercept"
!
  SN = 1_sikind
  SR = RND%PRNQ ( SN )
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N=1 srkind   pure random number correlation converged to ', stol, ' for m and converged to ', stol, ' for b at N = ', SN
        Exit
     Else
        SN = SN + 1_sikind
        SR = RND%PRNQ ( SN )
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', sm, sb
           Exit
        End If
     End If
  End Do
!
!****************************************************************************************************
! Generate srkind pseudo-random numbers and run until the slope of a least squares line through the data is zero and the intercept is 0.5
!****************************************************************************************************
!
  If ( .not. RND%set_Seed ( Seed_sikind ) ) Error Stop "set_Seed failed for PRNQ() slope/intercept with N=cnt_max"
!
  Ndata_srkind = RND%PRNQ ( Int(cnt_max,sikind), 1_sikind )
!
  SN = 1_sikind
  SR = Ndata_srkind(SN)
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
        Write ( *, '(2(a,1pe14.7),a,i10)' ) 'N>1 srkind   pure random number correlation converged to ', stol, ' for m and converged to ', stol, ' for b at N = ', SN
        Exit
     Else
        SN = SN + 1_sikind
        SR = Ndata_srkind(SN)
        cnt = cnt + 1_ikind
        If ( cnt .ge. cnt_max ) Then
           Write ( *, '(a,i10)' ) 'The number of points has exceeded ', cnt_max
           Write ( *, '(a,2(1pe30.17))' ) 'M and B are ', sm, sb
           Exit
        End If
     End If
  End Do
!
!****************************************************************************************************
! Test passed
!****************************************************************************************************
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
