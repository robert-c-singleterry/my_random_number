# Description

A psuedo-random number generator in (0,1] for rkind (Real64) and srkind (Real128) with routines that are impure and pure.  The impure version uses a 128-bit SplitMix64 seeder with a Xoshiro256** engine found with Google AI and modified to fit the project.  The pure version just uses the 128-bit SplitMix64 seeder with the seed tied to the index of the loop. Both rkind generators use the same algorithm as the srkind generator but then casts the srkind value to rkind.  The rkind, srkind, ikind, and sikind values must be Real64, Real128, Int32, Int64 or it fails.  This is NOT checked for yet.

# Objects Created

Objects created:
- Random_Number_Data

Public Functions:
- set_Seed ( Seed )
   * Seed   - ikind: the starting seed for all the rkind generators
   * Result - logical: .true. if successful and .false. if not
- set_Seed ( Seed )
   * Seed   - sikind: the starting seed for all the srkind generators
   * Result - logical: .true. if successful and .false. if not
- RN  ( debug= )
   * debug  - logical,Optional: a flag to write the random number created to the screen
   * Result - rkind: a psuedo-random number
- RN  ( N, debug= )
   * N      - ikind: the number of random numbers to generate
   * debug  - logical,Optional: a flag to write the random number created to the screen
   * Result - rkind,dim(:): a psuedo-random number array
- RNQ ( debug= )
   * debug  - logical,Optional: a flag to write the random number created to the screen
   * Result - srkind: a psuedo-random number
- RNQ ( N, debug= )
   * N      - sikind: the number of random numbers to generate
   * debug  - logical,Optional: a flag to write the random number created to the screen
   * Result - srkind,sim(:): a psuedo-random number array
- PRN ( index )
   * index  - ikind: a starting index value to modify the state of the psuedo-random number generator
   * Result - rkind: a psuedo-random number
- PRN ( N, index )
   * N      - ikind: the number of random numbers to generate
   * index  - ikind: a starting index value to modify the state of the psuedo-random number generator
   * Result - rkind,dim(:): a psuedo-random number array
- PRNQ ( index )
   * index  - sikind: a starting index value to modify the state of the psuedo-random number generator
   * Result - srkind: a psuedo-random number
- PRNQ ( N, index )
   * N      - sikind: the number of random numbers to generate
   * index  - sikind: a starting index value to modify the state of the psuedo-random number generator
   * Result - srkind,dim(:): a psuedo-random number array

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use random_number_data_mod
!
Integer(KIND=ikind)                          :: i, seed_ikind  = 1234567890_ikind
Integer(KIND=sikind)                         ::    seed_sikind = 123456789012_sikind
Real(KIND=rkind),  Allocatable, Dimension(:) :: data_rkind
Real(KIND=srkind), Allocatable, Dimension(:) :: data_srkind
Type ( Random_Number_Data )                  :: RND
!
Allocate ( data_rkind (10) )
Allocate ( data_srkind(10) )
!
If ( RND%set_Seed ( seed_ikind ) ) Then
   Do i = 1, 10
      data_rkind (i) = RND%PRN  ( i )
   End Do
End If
!
If ( RND%set_Seed ( seed_sikind ) ) Then
   Do i = 1, 10
      data_srkind(i) = RND%PRNQ ( Int(i,sikind) )
   End Do
End If
!
If ( RND%set_Seed ( seed_ikind ) ) Then
   Do i = 1, 10
      data_rkind (i) = RND%RN ()
   End Do
End If
!
If ( RND%set_Seed ( seed_sikind ) ) Then
   Do i = 1, 10
      data_srkind(i) = RND%RNQ()
   End Do
End If
!
If ( RND%set_Seed ( seed_ikind ) ) Then
   data_rkind = RND%PRN ( 10_ikind, 1_ikind )
End If
!
If ( RND%set_Seed ( seed_sikind ) ) Then
   data_rkind = RND%PRNQ ( 10_sikind, 1_sikind )
End If
!
If ( RND%set_Seed ( seed_ikind ) ) Then
   data_rkind = RND%RN ( 10_ikind, 1_ikind )
End If
!
If ( RND%set_Seed ( seed_sikind ) ) Then
   data_srkind = RND%RNQ ( 10_sikind, 1_sikind )
End If
```

# Called Objects

- kind_parameters_mod

# Testing

Tested for up to 100 million random numbers so that the slope and y-intercept are 0.0 and 0.5 to a small tolerance (10^(-11)).

# Left to do

1. check Real64, Int32, Real128, and Int64 in rkind, ikind, srkind, and sikind before execution
2. make work with gfortran 16 as do concurrent cannot have a default clause
3. make work with ifx/lfortran/gfortran coarrays (OpenMP/OpenMPI)
