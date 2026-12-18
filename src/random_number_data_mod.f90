Module random_number_data_mod
!
!====================================================================================================
!
! Uniform Random Number Generator (rkind and srkind) in the interval [0,1)
!
! Google AI: Combine two 64-bit xoshiroda256** generators to fill the 113-bit
!            significand of an IEEE 754 binary128 float.
!
! Modified by Robert Singleterry, 2026-Nov-19 for Fortran 2023 and OOP
!
! Usage (absolute arguments, not optional):
! rkind : number = RND%RN  ()
! srkind: number = RND%RNQ ()
! rkind : number = RND%PRN ( seed, iteration )
! srkind: number = RND%PRNQ( seed, iteration )
!
! The 64-bit (rkind) version calculates the 128-bit (srkind) version and truncates it to rkind.
!    NOTE: the kinds are not checked, so it is assumed that
!        rkind = Real64
!       srkind = Real128
!        ikind = Int32
!       srkind = Int64
! This needs to be checked upon usage
!
! RN /RNQ  are impure
! PRN/PRNQ are   pure
!
!====================================================================================================
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public  :: Random_Number_Data
!
!====================================================================================================
!
  Integer(KIND=sikind), Parameter :: Seed1 = int ( z'9E3779B97F4A7C15', sikind )
  Integer(KIND=sikind), Parameter :: Seed2 = int ( z'BF58476D1CE4E5B9', sikind )
  Integer(KIND=sikind), Parameter :: Seed3 = int ( z'94D049BB133111EB', sikind )
  Integer(KIND=sikind), Parameter :: Seed4 = int ( z'D1B54A32D192ED03', sikind )
!
  Integer(KIND=sikind), Parameter :: Scale = int ( z'20000000000000',   sikind )
!
  Integer(KIND=sikind), Parameter :: S1    = int ( z'123456789ABCDEF0', sikind )
  Integer(KIND=sikind), Parameter :: S2    = int ( z'0FEDCBA987654321', sikind )
  Integer(KIND=sikind), Parameter :: S3    = int ( z'1122334455667788', sikind )
  Integer(KIND=sikind), Parameter :: S4    = int ( z'8877665544332211', sikind )
!
! Scale factors: 2^(-53) and 2^(-113)
  Real(KIND=srkind),    Parameter :: scale_hi = 2.0_srkind ** ( -53)
  Real(KIND=srkind),    Parameter :: scale_lo = 2.0_srkind ** (-113)
!
! Scale factors: 2^(56) and 2^(113)
  Real(KIND=srkind),    Parameter :: Pscale_hi = 2.0_srkind ** ( 56)
  Real(KIND=srkind),    Parameter :: Pscale_lo = 1.0_rkind / ( 2.0_srkind ** (113) )
!
!====================================================================================================
!
  Type Xoshiro256ss_Data
     Integer(KIND=sikind), Dimension(4) :: s
     Logical                            :: First = .true.
  Contains
     Procedure, Public  :: Xoshiro_Next
     Procedure, Public  :: Reset
  End Type Xoshiro256ss_Data
  Interface
!
     Module Impure Elemental Function Xoshiro_Next ( this ) Result ( res )
       Implicit None
       Class ( Xoshiro256ss_Data ), Intent(inout) :: this
       Integer(KIND=sikind)                       :: res
     End Function Xoshiro_Next
!
     Module Function Reset ( this ) Result ( Success )
       Implicit None
       Class ( Xoshiro256ss_Data ), Intent(inout) :: this
       Logical                                    :: Success
     End Function Reset
!
  End Interface
!
!====================================================================================================
!
  Type Random_Number_Data
!
     Private
!
     Logical                    :: Initialized = .false.
!
     Type ( Xoshiro256ss_Data ) :: gen_hi
     Type ( Xoshiro256ss_Data ) :: gen_lo
!
  Contains
!
     Procedure, Public  :: RN,  PRN
     Procedure, Public  :: RNQ, PRNQ
     Procedure, Public  :: get_RN_Init
     Procedure, Public  :: RN_Reset
!
  End Type Random_Number_Data
!
!====================================================================================================
!
  Interface
!
     Module Function RN ( RND, Seed, debug ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),  Intent(inout) :: RND
       Integer(KIND=ikind), Optional, Intent(in)    :: Seed
       Logical,             Optional, Intent(in)    :: debug
       Real(KIND=rkind)                             :: res
     End Function RN
!
     Module Function RNQ ( RND, Seed, debug ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),   Intent(inout) :: RND
       Integer(KIND=sikind), Optional, Intent(in)    :: Seed
       Logical,              Optional, Intent(in)    :: debug
       Real(KIND=srkind)                             :: res
     End Function RNQ
!
     Module Pure Function PRN ( RND, Seed, index ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),  Intent(in) :: RND
       Integer(KIND=ikind),           Intent(in) :: Seed, index
       Real(KIND=rkind)                          :: res
     End Function PRN
!
     Module Pure Function PRNQ ( RND, Seed, index ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ), Intent(in) :: RND
       Integer(KIND=sikind),         Intent(in) :: Seed, index
       Real(KIND=srkind)                        :: res
     End Function PRNQ
!
     Module Pure Function get_RN_Init ( RND ) Result ( ans )
       Implicit None
       Class ( Random_Number_Data ), Intent(in) :: RND
       Logical                                  :: ans
     End Function get_RN_Init
!
     Module Function RN_Reset ( RND ) Result ( Success )
       Implicit None
       Class ( Random_Number_Data ), Intent(inout) :: RND
       Logical                                     :: Success
     End Function RN_Reset
!
  End Interface
!
End Module random_number_data_mod
