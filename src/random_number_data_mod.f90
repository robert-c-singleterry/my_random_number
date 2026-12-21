Module random_number_data_mod
!
!====================================================================================================
!
! Uniform Random Number Generator (rkind and srkind) in the interval [0,1)
!
! Google AI: Combine two 64-bit xoshiroda256** generators to fill the 113-bit
!            significand of an IEEE 754 binary128 float.  Use SplitMix64 to
!            generate the two 64 bit number shifted to fit properly.
!
! Modified by Robert Singleterry, 2026-Nov-19 for Fortran 2023 and OOP
!
! Usage:
!
! RN /PRN  : error = set_Seed (  ikind_Seed )
! RNQ/PRNQ : error = set_Seed ( sikind_Seed )
!
! Impure:
!  rkind : number = RND%RN  (    debug= )
!  rkind : array  = RND%RN  ( N, debug= )
! srkind : number = RND%RNQ (    debug= )
! srkind : array  = RND%RNQ ( N, debug= )
!
! Pure:
!  rkind : number = RND%PRN (          index )
!  rkind : array  = RND%PRN ( N, start_index )
! srkind : number = RND%PRNQ(          index )
! srkind : array  = RND%PRNQ( N, start_index )
!
! The 64-bit (rkind) versions calculate the 128-bit (srkind) versions and truncates it to rkind.
!    NOTE: the kinds are not checked, so it is mandatory that
!        rkind = Real64
!       srkind = Real128
!        ikind = Int32
!       srkind = Int64
! This needs to be checked upon usage and the right one chossen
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
!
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
     Integer(KIND=sikind)       :: Seed
!
     Logical                    :: Initialized = .false.
!
     Type ( Xoshiro256ss_Data ) :: gen_hi
     Type ( Xoshiro256ss_Data ) :: gen_lo
!
  Contains
!
     Procedure, Private ::             set_iSeed, set_siSeed
     Generic,   Public  :: set_Seed => set_iSeed, set_siSeed
!
     Procedure, Private ::             RN_1,   RN_N
     Generic,   Public  :: RN       => RN_1,   RN_N
!
     Procedure, Private ::             RNQ_1,  RNQ_N
     Generic,   Public  :: RNQ      => RNQ_1,  RNQ_N
!
     Procedure, Private ::             PRN_1,  PRN_N
     Generic,   Public  :: PRN      => PRN_1,  PRN_N
!
     Procedure, Private ::             PRNQ_1, PRNQ_N
     Generic,   Public  :: PRNQ     => PRNQ_1, PRNQ_N
!
  End Type Random_Number_Data
!
!====================================================================================================
!
  Interface
!
!****************************************************************************************************
! Impure ancillary functions
!****************************************************************************************************
!
     Module Function set_iSeed ( RND, Seed ) Result ( Success )
       Implicit None
       Class ( Random_Number_Data ), Intent(out) :: RND
       Integer(KIND=ikind),          Intent(in)  :: Seed
       Logical                                   :: Success
     End Function set_iSeed
!
     Module Function set_siSeed ( RND, Seed ) Result ( Success )
       Implicit None
       Class ( Random_Number_Data ), Intent(out) :: RND
       Integer(KIND=sikind),         Intent(in)  :: Seed
       Logical                                   :: Success
     End Function set_siSeed
!
!****************************************************************************************************
! Impure 64-bit results rkind
!****************************************************************************************************
!
     Module Function RN_1 ( RND, debug ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),  Intent(inout) :: RND
       Logical,             Optional, Intent(in)    :: debug
       Real(KIND=rkind)                             :: res
     End Function RN_1
!
     Module Function RN_N ( RND, N, debug ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),  Intent(inout) :: RND
       Integer(KIND=ikind),           Intent(in)    :: N
       Logical,             Optional, Intent(in)    :: debug
       Real(KIND=rkind), Allocatable, Dimension(:)  :: res
     End Function RN_N
!
!****************************************************************************************************
! Impure 128-bit results srkind
!****************************************************************************************************
!
     Module Function RNQ_1 ( RND, debug ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),   Intent(inout) :: RND
       Logical,              Optional, Intent(in)    :: debug
       Real(KIND=srkind)                             :: res
     End Function RNQ_1
!
     Module Function RNQ_N ( RND, N, debug ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),   Intent(inout) :: RND
       Integer(KIND=sikind),           Intent(in)    :: N
       Logical,              Optional, Intent(in)    :: debug
       Real(KIND=srkind), Allocatable, Dimension(:)  :: res
     End Function RNQ_N
!
!****************************************************************************************************
! Pure 64-bit results rkind
!****************************************************************************************************
!
     Module Pure Function PRN_1 ( RND, index ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),  Intent(in) :: RND
       Integer(KIND=ikind),           Intent(in) :: index
       Real(KIND=rkind)                          :: res
     End Function PRN_1
!
     Module Pure Function PRN_N ( RND, N, start_index ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),    Intent(in) :: RND
       Integer(KIND=ikind),             Intent(in) :: N, start_index
       Real(KIND=rkind), Allocatable, Dimension(:) :: res
     End Function PRN_N
!
!****************************************************************************************************
! Pure 128-bit results rkind
!****************************************************************************************************
!
     Module Pure Function PRNQ_1 ( RND, index ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ), Intent(in) :: RND
       Integer(KIND=sikind),         Intent(in) :: index
       Real(KIND=srkind)                        :: res
     End Function PRNQ_1
!
     Module Pure Function PRNQ_N ( RND, N, start_index ) Result ( res )
       Implicit None
       Class ( Random_Number_Data ),     Intent(in) :: RND
       Integer(KIND=sikind),             Intent(in) :: N, start_index
       Real(KIND=srkind), Allocatable, Dimension(:) :: res
     End Function PRNQ_N
!
  End Interface
!
End Module random_number_data_mod
