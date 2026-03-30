! Assignment 03 : Preventing Race Condition
program atomic
  use parameters
  integer, parameter :: timestep = 10000
  integer :: i

  call constructor()

  !$acc data copyin(u, flux, active_list)

  do i = 1, timestep
    call update_flux(u, flux, active_list, n_active)
  end do

  !$acc update self(u)

  print *, "sum of u = ", sum(u)

  deallocate(u)
  deallocate(flux)
  deallocate(active_list)

  !$acc end data

end program atomic

subroutine update_flux(u, flux, active_list, n_active)
  use parameters
  real*8, dimension(gridSize) :: u, flux
  integer, dimension(n_active) :: active_list
  integer :: n_active
  integer :: ic, idx

  !$acc parallel loop gang vector present(u, flux, active_list)
  do ic = 1, n_active
    idx = active_list(ic)

    !$acc atomic update
    u(idx) = u(idx) - flux(idx)
    !$acc atomic update
    u(idx+1) = u(idx+1) + flux(idx)
  end do
end subroutine update_flux
