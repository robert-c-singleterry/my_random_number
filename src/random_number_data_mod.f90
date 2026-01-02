Module random_number_data_mod
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Licensed under GNU LGPL license
!
! Reference:
!
!    David Bailey, Eric Barszcz, John Barton, D Browning, Robert Carter, Leonardo Dagum, Rod Fatoohi,
!    Samuel Fineberg, Paul Frederickson, Thomas Lasinski, Robert Schreiber, Horst Simon, V Venkatakrishnan,
!    Sisira Weeratunga, "The NAS Parallel Benchmarks," RNR Technical Report RNR-94-007, March 1994.
!
!    Donald Knuth, "The Art of Computer Programming," Volume 2, Seminumerical Algorithms, Third Edition,
!    Addison Wesley, 1997, ISBN: 0201896842, LC: QA76.6.K64.
!
! Fortran 90 version John Burkardt
!
! Modified by Robert Singleterry, 2020-Apr-18, NASA Langley Research Center
! Fortran 2018 and OOP
!
! Usage:
! number = RND%RN()
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public  :: Random_Number_Data
!
  Type Random_Number_Data
     Private
     Logical          :: init = .true.
     Real(KIND=rkind) :: a1, a2
     Real(KIND=rkind) :: r23, r46, t23, t46
     Real(KIND=rkind) :: x = 4674638593428523.0_rkind
  Contains
     Procedure, Private :: RN_Init
     Procedure, Public  :: RN
  End Type Random_Number_Data
!
  Real(KIND=rkind), Parameter :: xmax = 70368744177664.0_rkind
  Real(KIND=rkind), Parameter :: a = 1220703125.0_rkind, xz = 314159265.0_rkind
!
  Interface
!
     Module Subroutine RN_Init ( RND )
       Implicit None
       Class ( Random_Number_Data ) :: RND
     End Subroutine RN_Init
!
     Module Function RN ( RND ) Result ( r )
       Implicit None
       Class ( Random_Number_Data ) :: RND
       Real(KIND=rkind)             :: r
     End Function RN
!
  End Interface
!
End Module random_number_data_mod
