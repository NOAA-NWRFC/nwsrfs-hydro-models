subroutine uh2p_get_scale_root(shape, toc, dt_hours, scale)

! !     Subroutine Description
! !     -----------------------------------
! !     The uh2p_get_scale_root wrapper subroutine finds the
! !     scale gamma unit hydrograph parameter given the
! !     shape and toc parameter
! !     Arguments
! !     -----------------------------------
! !     INPUTS
! !     shape:  gamma distribution shape parameter (double)
! !     toc:  the total length of the UH  (double)
! !     dt_hours:  time step in hours (double)
! !     OUTPUTS
! !     scale:  gamma distribution scale parameter (double)

  use uh_optim

  implicit none

  double precision, intent(in):: shape, toc, dt_hours

  double precision:: machine_eps, t, a, b
  double precision, intent(out):: scale
  integer, parameter:: max_len = 1000

  scale = 0
  ! write(*,*)shape, toc, dt_hours, max_len

  ! tolerances
  machine_eps = epsilon(machine_eps)
  t = sqrt(machine_eps)

  ! lower and upper limits
  a = 0.02d0
  b = scale_uplimit(shape, dt_hours, max_len)

  ! Correctly retaining the rising limb makes longer durations reachable.
  ! Preserve the historical bracket for existing calibrations, but expand
  ! to the search's original scale ceiling when both ends are too short.
  if (uh2p_len_obj_root(a, shape, toc, dt_hours) < 0d0 .and. &
      uh2p_len_obj_root(b, shape, toc, dt_hours) < 0d0) then
    b = max(b, 5d0)
  end if

  ! write(*,*)a, b, machine_eps, t, scale, shape, toc, dt_hours
  scale = zero_uh2p(a, b, t, shape, toc, dt_hours)

end subroutine

subroutine uh2p_len_obj_root_test(scale, shape, toc, dt_hours, obj)

  use uh_optim

  double precision, intent(in):: shape, scale, dt_hours, toc
  double precision:: obj
  integer:: uh_len
  integer, parameter:: m = 1000

  ! write(*,*)shape, scale, dt_hours, toc
  obj = 0
  uh_len = 0

  ! add one to the length because the first ordinate is at time 0
  uh_len = idnint(toc/dt_hours)+1
  ! write(*,*)uh_len, shape, scale, dt_hours
  obj = dble(uh2p_len(shape, scale, dt_hours, m) - uh_len)
end subroutine

subroutine uh2p_call(shape, scale, timestep, max_len,uh)

! !     Subroutine Description
! !     -----------------------------------
! !     The uh2p_call subroutine is a wrapper that calculates
! !     a gamma distibution shaped unit hydrograph given the shape
! !     and scale parameter
! !     Arguments
! !     -----------------------------------
! !     INPUTS
! !     shape:  gamma distribution shape parameter (double)
! !     scale:  gamma distribution scale parameter (double)
! !     timestep:  time step in hours (double)
! !     dt_hours:  time step in hours (double)
! !     max_len:  Maximum length of the integer (integer)
! !     OUTPUTS
! !     uh:  gamma distribution shapped unit hydrograph (double array)

  use uh_optim
  
  double precision, intent(in):: shape, scale, timestep
  integer, intent(in):: max_len

  double precision, dimension(max_len), intent(out):: uh
  
  uh=uh2p(shape, scale, timestep, max_len)

end subroutine
