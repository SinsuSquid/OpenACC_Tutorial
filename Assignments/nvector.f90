! Assignment 02 : CPU nvector to GPU 1 Thread = 1 Grid

program nvector
  use parameters
  implicit none
  
  call constructor()

  call main_solver(u, n_active)

  print *, "Final sum of u : ", sum(u)

  deallocate(u)
  deallocate(flux)
  deallocate(active_list)

end program nvector

subroutine main_solver(u, n_active)
  use parameters
  implicit none
  real*8, dimension(gridSize), intent(inout) :: u
  integer :: n_active
  integer :: i, ic, ngrid
  integer, dimension(nvector) :: ind_grid

! for cpu
! do ic = 1, n_active, nvector
!   ngrid = min(n_active - ic + 1, nvector)
!   do i = 1, ngrid
!     ind_grid(i) = ic + i - 1
!   end do
!   call sub_solver_cpu(u, ind_grid, ngrid)
! end do
! for cpu

! for gpu

  !$acc data copyin(u)
  !$acc parallel loop private(ic) present(u)
  do ic = 1, n_active
    call sub_solver_gpu(u, ic)
  end do 
  !$acc update self(u)
  !$acc end data
end subroutine main_solver

subroutine sub_solver_gpu(u, i)
  use parameters
  implicit none
  real*8, dimension(gridSize), intent(inout) :: u
  integer, intent(in) :: i

  u(i) = u(i) * 2.d0

end subroutine sub_solver_gpu

subroutine sub_solver_cpu(u, ind_grid, ngrid)
  use parameters
  implicit none
  real*8, dimension(gridSize), intent(inout) :: u
  integer, intent(in) :: ngrid
  integer, dimension(ngrid), intent(in) :: ind_grid
  integer :: i, idx

  do i = 1, ngrid
    idx = ind_grid(i)
    u(idx) = u(idx) * 2.d0
  end do
end subroutine sub_solver_cpu
