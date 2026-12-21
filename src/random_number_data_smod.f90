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
  Module Procedure RN_1
!
     Logical :: yes
!
     If ( Present(debug) ) Then
        yes = debug
     Else
        yes = .false.
     End If
!
     If ( RND%Initialized ) Then
        res = Real ( RND%RNQ ( debug=yes ), rkind )
        If ( yes ) Write ( *, '(a,1pe26.16)' ) '16 digit random number used = ', res
     Else
        Error Stop "RN: Random Number Generator not initialized use set_iSeed first"
     End If
!
  End Procedure RN_1
!
!****************************************************************************************************
!
  Module Procedure RN_N
     Integer(KIND=ikind) :: i
     Allocate ( res(N) )
     Do i = 1, N
        res(i) = RND%RN_1 ( debug=debug )
     End Do
  End Procedure RN_N
!
!****************************************************************************************************
!
  Module Procedure RNQ_1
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
        Error Stop "RNQ: Random Number Generator not initialized use set_iSeed first"
!
     End If
!
   End Procedure RNQ_1
!
!****************************************************************************************************
!
  Module Procedure RNQ_N
     Integer(KIND=sikind) :: i
     Allocate ( res(N) )
     Do i = 1, N
        res(i) = RND%RNQ_1 ( debug=debug )
     End Do
  End Procedure RNQ_N
!
!****************************************************************************************************
!
  Module Procedure PRN_1
!
     res = Real ( RND%PRNQ_1 ( Int(index,sikind) ), rkind )
!
  End Procedure PRN_1
!
!****************************************************************************************************
!
  Module Procedure PRN_N
!
     Integer(KIND=ikind) :: i
     Allocate ( res(N) )
     Do Concurrent ( i = 1:N ) Default ( none ) Shared ( start_index )
        res(i) = Real ( RND%PRNQ_1 ( Int(i,sikind)+Int(start_index,sikind)-1_sikind ), rkind )
     End Do
!
  End Procedure PRN_N
!
!****************************************************************************************************
!
  Module Procedure PRNQ_1
!
     Integer(KIND=sikind) :: local_state, h1, h2
     Real(KIND=srkind)    :: hi, lo
!
     local_state = RND%Seed + index * Seed1
!
     h1 = PSplitMix64 ( local_state )
     h2 = PSplitMix64 ( h1 + Seed4  )
!
     hi = Real ( shiftr ( h1, 7 ), srkind ) * Pscale_hi
     lo = Real ( shiftr ( h2, 8 ), srkind )
!
     res = ( hi + lo ) * Pscale_lo
!
   End Procedure PRNQ_1
!
!****************************************************************************************************
!
  Module Procedure PRNQ_N
!
     Integer(KIND=sikind) :: i
     Allocate ( res(N) )
     Do Concurrent ( i = 1:N ) Default ( none )
        res(i) = Real ( RND%PRNQ_1 ( start_index+i-1_sikind ), srkind )
     End Do
!
  End Procedure PRNQ_N
!
!****************************************************************************************************
!
  Module Procedure set_iSeed
      Success = .false.
      If ( .not. RND%set_siSeed ( Int ( Seed, sikind ) ) ) Then
         Write ( *, '(a)' ) 'set_iSeed: set_siSeed failed'
         Return
      End If
      Success = .true.
  End Procedure set_iSeed
!
!****************************************************************************************************
!
  Module Procedure set_siSeed
!
     Integer(KIND=ikind) :: i
!
     Success = .false.
!
     RND%Initialized = .false.
!
     RND%Seed = Seed
!
     If ( .not. RND%gen_hi%Reset() ) Then
        Write ( *, '(a)' ) 'gen_hi%Reset failed'
        Return
     End If
     If ( .not. RND%gen_lo%Reset() ) Then
        Write ( *, '(a)' ) 'gen_lo%Reset failed'
        Return
     End If
!
     Do i = 1, 4
        RND%gen_hi%s(i) = splitmix64(RND%Seed)
     End Do
     Do i = 1, 4
        RND%gen_lo%s(i) = splitmix64(RND%Seed)
     End Do
!
     RND%Initialized = .true.
!
     Success = .true.
!
  End Procedure set_siSeed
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
   Pure Function PSplitMix64 ( state ) Result ( r )
!
     Implicit None
!
     Integer(KIND=sikind), intent(in) :: state
     Integer(KIND=sikind)             :: r, z
!
     z = state                        + Seed1
     z = ieor ( z, shiftr ( z, 30 ) ) * Seed2
     z = ieor ( z, shiftr ( z, 27 ) ) * Seed3
     r = ieor ( z, shiftr ( z, 31 ) )
!
   End Function PSplitMix64
!
!****************************************************************************************************
!
End Submodule random_number_data_smod
