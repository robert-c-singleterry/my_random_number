Submodule ( random_number_data_mod ) random_number_data_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
!
   Module Procedure Xoshiro_Next
!
      Integer(KIND=sikind) :: t
!
      If ( this%First ) Then
         this%s = [ S1, S2, S3, S4 ]
         this%First = .false.
      End If
!
!
      res       = ishftc ( this%s(2) * 5,        7 ) * 9_sikind
!
      t         = ishft  ( this%s(2), 17           )
!
      this%s(3) = ieor   ( this%s(3), this%s(1)    )
      this%s(4) = ieor   ( this%s(4), this%s(2)    )
      this%s(2) = ieor   ( this%s(2), this%s(3)    )
      this%s(1) = ieor   ( this%s(1), this%s(4)    )
!
      this%s(3) = ieor   ( this%s(3), t            )
      this%s(4) = ishftc ( this%s(4), 45           )
!
   End Procedure Xoshiro_Next
!
!****************************************************************************************************
!
   Module Procedure Reset
      Success = .false.
      this%First = .true.
      this%s = [ S1, S2, S3, S4 ]
      Success = .true.
   End Procedure Reset
!
!****************************************************************************************************
!
  Module Procedure RN
!
     Logical :: yes
!
     If ( Present(debug) ) Then
        yes = debug
     Else
        yes = .false.
     End If
!
     If ( Present(Seed) ) Then
        If ( .not. RNQ_Init ( RND, Int ( Seed, sikind ) ) ) Then
           Error Stop "RN: RNQ_Init failed"
        Else
           If ( yes ) Write ( *, '(a,i20)' ) 'RN: RNQ_Init with seed = ', Seed
        End If
     End If
!
     If ( RND%Initialized ) Then
        res = Real ( RND%RNQ(), rkind )
        If ( yes ) Write ( *, '(a,1pe26.16)' ) '16 digit random number used = ', res
     Else
        Error Stop "RN: Random Number Generator not initialized"
     End If
!
  End Procedure RN
!
!****************************************************************************************************
!
  Module Procedure RNQ
!
     Integer(KIND=sikind) :: r_hi, r_lo
     Logical              :: yes
!
     If ( Present(debug) ) Then
        yes = debug
     Else
        yes = .false.
     End If
!
     If ( .not. RND%Initialized ) Then
        If ( Present ( Seed ) ) Then
           If ( .not. RNQ_Init ( RND, Seed ) ) Then
              Error Stop "RNQ: RNQ_Init failed"
           Else
              If ( yes ) Write ( *, '(a,i20)' ) 'RN: RNQ_Init with seed = ', Seed
           End If
        End If
     End If
!
     If ( RND%Initialized ) Then
!
! Logical right shifts via ishft(..., -k) extract unsigned top bits
! 1. Top 53 bits from first generator
        r_hi = ishft ( RND%gen_hi%Xoshiro_Next(), -11 )
!
! 2. Top 60 bits from second generator
        r_lo = ishft ( RND%gen_lo%Xoshiro_Next(),  -4 )
!
! Combine into [0, 1) without rounding collisions
        res = Real ( r_hi, srkind ) * scale_hi + Real ( r_lo, srkind ) * scale_lo
        If ( yes ) Write ( *, '(a,1pe46.36)' ) '36 digit random number used = ', res
!
     Else
!
        Error Stop "RNQ: Random Number Generator not initialized"
!
     End If
!
   End Procedure RNQ
!
!****************************************************************************************************
!
   Module Procedure get_RN_Init
      ans = RND%Initialized
   End Procedure get_RN_Init
!
!****************************************************************************************************
!
   Module Procedure RN_Reset
      Success = .false.
      If ( .not. RND%gen_hi%Reset() ) Then
         Write ( *, '(a)' ) 'gen_hi%Reset failed'
         Return
      End If
      If ( .not. RND%gen_lo%Reset() ) Then
         Write ( *, '(a)' ) 'gen_lo%Reset failed'
         Return
      End If
      RND%Initialized = .false.
      Success = .true.
   End Procedure RN_Reset
!
!****************************************************************************************************
!
  Function RNQ_Init ( this, Seed ) Result ( Success )
!
    Implicit None
!
    Type ( Random_Number_Data ), Intent(inout) :: this
    Integer(KIND=sikind),        Intent(in)    :: Seed
    Logical                                    :: Success
!
    Integer(KIND=ikind)                        :: i
!
    Success          = .false.
    this%Initialized = .false.
!
    Do i = 1, 4
       this%gen_hi%s(i) = splitmix64(Seed)
    End Do
    Do i = 1, 4
       this%gen_lo%s(i) = splitmix64(Seed)
    End Do
!
    this%Initialized = .true.
    Success          = .true.
!
  End Function RNQ_Init
!
!****************************************************************************************************
!
   Pure Function SplitMix64 ( state ) Result ( r )
!
     Implicit None
!
     Integer(KIND=sikind), intent(in) :: state
     Integer(KIND=sikind)             :: r, z
!
     z = state                        + Seed1
     z = ieor ( z, ishft ( z, -30 ) ) * Seed2
     z = ieor ( z, ishft ( z, -27 ) ) * Seed3
     r = ieor ( z, ishft ( z, -31 ) )
!
   End Function SplitMix64
!
!****************************************************************************************************
!
End Submodule random_number_data_smod
