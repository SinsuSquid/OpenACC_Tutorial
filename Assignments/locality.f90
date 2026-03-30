! Assignment 01 : Data Locality & Gathering
program locality
  use parameters
  implicit none
  real*8, dimension(:), allocatable :: send_buf
  integer :: i
  real :: r

  call constructor()
  allocate(send_buf(1:n_active))
  
  !$acc data copyin(u, active_list) create(send_buf)
  call pack_data(u, active_list, send_buf, n_active)
  !$acc update self(send_buf)

  print *, "Sum of send_buf : ", sum(send_buf)

  deallocate(u)
  deallocate(flux)
  deallocate(active_list)
  deallocate(send_buf)

  !$acc end data

end program locality

subroutine pack_data(u, active_list, send_buf, n_active)
  use parameters
  implicit none
  integer, dimension(n_active), intent(in) :: active_list
  real*8, dimension(gridSize), intent(in) :: u
  real*8, dimension(n_active), intent(out) :: send_buf
  integer :: i, idx, n_active

  !$acc parallel loop present(u, active_list) private(idx)
  do i = 1, n_active
    idx = active_list(i)
    send_buf(i) = u(idx)
  end do

end subroutine pack_data
