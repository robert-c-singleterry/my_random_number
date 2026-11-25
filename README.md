# Description

A psuedo-random number generator in (0,1] for rkind (Real64) and srkind (Real128).  This uses a 128-bit SplitMix seeder with a Xoshiro256** engine found with Google AI and modified to fit the project.  The rkind generator uses the same algorithm as the srkind generator but then casts the srkind value to rkind.

# Objects Created

Objects created:
- Random_Number_Data

Public Functions:
- RN  ()
   * Result - rkind: a psuedo-random number (checks for initialization)
- RNQ ()
   * Result - srkind: a psuedo-random number (checks for initialization)
- RN  ( seed )
   * seed   - ikind: a seed for the random number generator
   * Result - rkind: a psuedo-random number but do not use
- RNQ ( seed )
   * seed   - sikind: a seed for the random number generator
   * Result - srkind: a psuedo-random number but do not use
- get_RN_Init ()
   * Result - log: the value of the random number initialization flag

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use random_number_data_mod
!
Integer(KIND=ikind)         :: seed_ikind  = 1234567890_ikind
Integer(KIND=sikind)        :: seed_sikind = 123456789012_sikind
Real(KIND=rkind)            :: data_rkind
Real(KIND=srkind)           :: data_srkind
Type ( Random_Number_Data ) :: RND
!
data_rkind  = RND%RN ( seed_ikind  )
data_srkind = RND%RNQ( seed_sikind )
!
If ( RND%get_RN_Init () ) Then
   data_rkind  = RND%RN ()
   data_srkind = RND%RNQ()
End If
```

# Called Objects

- kind_parameters_mod

# Testing

Tested for up to 10 million random numbers, that the slope and y-intercept are 0.0 and 0.5 to a small tolerance.

# Left to do

1. make work with AVX
2. make work with gfortran coarrays (OpenMP - shared memory)
3. make work with ofx coarrays (OpenMPI - shared nodes on a network)
