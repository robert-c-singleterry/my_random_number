# Description

A psuedo-random number generator without seed or user initalization.  Based off of John Burkerdt's code modified to be OOP and 2018 standard Fortran.

# Objects Created

Objects created:
- Random_Number_Data

Public Functions:
- RN ( )
   * Result - rkind: a psuedo-random number

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use random_number_data_mod
!
Real(KIND=rkind)            :: data
Type ( Random_Number_Data ) :: RND
!
data = RND%RN()
```

# Called Objects

- kind_parameters_mod

# Testing

No extra testing needed.

# Left to do

- nothing
