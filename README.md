# Description

A psuedo-random number generator in (0,1] for rkind (Real64) and srkind (Real128).  This uses a 128-bit SplitMix64 seeder with a Xoshiro256** engine found with Google AI and modified to fit the project.  The rkind generator uses the same algorithm as the srkind generator but then casts the srkind value to rkind.

# Objects Created

Objects created:
- Random_Number_Data

Public Functions:
- RN  ( seed=, debug= )
   * seed   - ikind,Optional: the seed value to restart the psuedo-random number generator
   * debug  - logical,Optional: a flag to write the random number created to the screen
   * Result - rkind: a psuedo-random number (checks for initialization)
- RNQ ( seed=, debug= )
   * seed   - sikind,Optional: the seed value to restart the psuedo-random number generator
   * debug  - logical,Optional: a flag to write the random number created to the screen
   * Result - srkind: a psuedo-random number (checks for initialization)
- get_RN_Init ()
   * Result - log: the value of the random number initialization flag
- RM_Reset ()
   * Result - log: .true. if successful and .false. if not

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use random_number_data_mod
!
Integer(KIND=ikind)                          :: seed_ikind  = 1234567890_ikind
Integer(KIND=sikind)                         :: seed_sikind = 123456789012_sikind
Real(KIND=rkind),  Allocatable, Dimension(:) :: data_rkind
Real(KIND=srkind), Allocatable, Dimension(:) :: data_srkind
Type ( Random_Number_Data )                  :: RND
!
Allocate ( data_rkind (10) )
Allocate ( data_srkind(10) )
!
Do i = 1, 10
   If ( RND%get_RN_Init () ) Then
      data_rkind (i) = RND%RN ()
      data_srkind(i) = RND%RNQ()
   Else
      data_rkind (i) = RND%RN ( seed=seed_ikind  )
      data_srkind(i) = RND%RNQ( seed=seed_sikind )
   End If
End Do
!
If ( .not. RND%RN_Reset() ) Error Stop "RN_Reset failed"
```

# Called Objects

- kind_parameters_mod

# Testing

Tested for up to 100 million random numbers, that the slope and y-intercept are 0.0 and 0.5 to a small tolerance (10^(-11)).

# Left to do

1. make work with AVX
2. make work with gfortran coarrays (OpenMP - shared memory)
3. make work with ofx coarrays (OpenMPI - shared nodes on a network)
4. For OpenMP and OpenMPI, block or restart the generator for each thread/image
