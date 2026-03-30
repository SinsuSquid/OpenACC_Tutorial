module mymodule
  implicit none
contains

        subroutine saxpy_serial(n, a, x, y)

          real :: x(:,:,:), y(:,:,:), a
          integer(kind=8) :: n, i, j, k

          do i = 1, n
            do j = 1, n
             do k = 1, n
              y(i,j,k) = a * x(i,j,k) + y(i,j,k)
             end do
            end do
          end do

        end subroutine saxpy_serial

        subroutine saxpy_parallel(n, a, x, y)

          real :: x(:,:,:), y(:,:,:), a
          integer(kind=8) :: n, i, j, k

          !$acc kernels
          do i = 1, n
            do j = 1, n
             do k = 1, n
              y(i,j,k) = a * x(i,j,k) + y(i,j,k)
             end do
            end do
          end do
          !$acc end kernels

        end subroutine saxpy_parallel
end module mymodule

program main

  use mymodule

  implicit none

  real(kind=8) :: start, finish
  integer(kind=8), parameter :: sz = 10**3
  integer(kind=8) :: i,j,k 
  
  real :: x_d(1:sz,1:sz,1:sz), y_d(1:sz,1:sz,1:sz)

  do i = 1, sz
    do j = 1, sz
     do k = 1, sz
        x_d(i,j,k) = real(i) + real(j) + real(k)
        y_d(i,j,k) = real(i) + real(j) + real(k)
      end do
    end do
  end do

  call cpu_time(start)
  
  call saxpy_serial(sz, 2.0, x_d, y_d)

  call cpu_time(finish)

  WRITE(*,*) "Elapsed Time (Serial) : ", real(finish-start)

  do i = 1, sz
    do j = 1, sz
     do k = 1, sz
        x_d(i,j,k) = real(i) + real(j) + real(k)
        y_d(i,j,k) = real(i) + real(j) + real(k)
      end do
    end do
  end do

  call cpu_time(start)
  
  call saxpy_serial(sz, 2.0, x_d, y_d)

  call cpu_time(finish)

  WRITE(*,*) "Elapsed Time (Parallel) : ", real(finish-start)

end program main


