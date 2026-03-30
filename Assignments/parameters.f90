module parameters
  implicit none
  integer, parameter :: gridSize = 10000000
  integer, parameter :: nvector = 1024
  integer, parameter :: n_active = 100000

  real*8, dimension(:), allocatable :: u
  real*8, dimension(:), allocatable :: flux
  integer, dimension(:), allocatable :: active_list

  contains

  subroutine constructor()
    implicit none
    integer :: i, seed
    real :: r

    seed = 202603013
    call random_seed(seed)

    allocate(u(1:gridSize))
    allocate(flux(1:gridSize))
    allocate(active_list(1:n_active))

    do i = 1, gridSize
      call random_number(r)
      u(i) = dble(r)
      flux(i) = dble(r) - 0.5d0
    end do

    do i = 1, n_active
      call random_number(r)
      active_list(i) = floor(r * gridSize)
    end do

    do i = 1, gridSize
      call random_number(r)
      flux(i) = dble(r) - 0.5d0
    end do

    end subroutine constructor

end module parameters
