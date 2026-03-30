MODULE grid

  IMPLICIT NONE
  REAL(8), DIMENSION(:,:), ALLOCATABLE :: before, after
  INTEGER, PARAMETER :: gridSize = 500

  CONTAINS

  SUBROUTINE printGrid(n, grid)

  IMPLICIT NONE

  INTEGER :: i, j, n
  REAL(8), DIMENSION(:,:) :: grid

  DO i = 2, n+1
    DO j = 2, n+1
      WRITE(*,"(F9.3)",ADVANCE="NO") grid(i,j)
    END DO
    WRITE(*,*)
  END DO
  
  WRITE(*,*)

  END SUBROUTINE printGrid

  SUBROUTINE heatCycle(n, before, after, maxDT)

    IMPLICIT NONE

    INTEGER :: i, j, n
    REAL(8), DIMENSION(:,:) :: before, after
    REAL(8) :: maxDT, dt

    maxDT = 0.0d0

    !$acc parallel loop collapse(2) present(before, after) private(dt) reduction(max:maxDT)
    DO j = 2, n+1
      DO i = 2, n+1
        after(i,j) = 0.25d0 * (before(i, j-1) + before(i, j+1) + before(i-1,j) + before(i+1,j))  
        dt = DABS(after(i, j) - before(i, j))
        maxDT = MAX(maxDT, dt)
      END DO
    END DO

    !$acc parallel loop collapse(2) present(before, after)
    DO j = 2, n+1
      DO i = 2, n+1
        before(i,j) = after(i,j)
      END DO
    END DO

  END SUBROUTINE heatCycle

END MODULE grid

PROGRAM laplace

USE grid

IMPLICIT NONE

! Basic Iterators
INTEGER :: i, j
INTEGER :: count

REAL(8) :: maxDT
REAL(8), PARAMETER :: threshold = 0.001d0

! Initialize Grid
ALLOCATE(before(gridSize+2, gridSize+2))
ALLOCATE(after(gridSize+2, gridSize+2))

DO j = 2, gridSize + 1
  DO i = 2, gridSize + 1
    before(i,j) = 0.0d0
  END DO
END DO

! Boundary Condition
DO i = 2, gridSize+1
  before(gridSize + 2, i) = 100d0 / gridSize * (i-1)
  before(i, gridSize + 2) = 100d0 / gridSize * (i-1)
  after(gridSize + 2, i) = 100d0 / gridSize * (i-1)
  after(i, gridSize + 2) = 100d0 / gridSize * (i-1)
END DO
  before(gridSize + 2, gridSize + 2) = 1000d0
  after(gridSize + 2, gridSize + 2) = 1000d0

! Heating Cycle
count = 0

!$acc data copyin(before, after)
DO WHILE ((count .EQ. 0) .OR. (maxDT > threshold))
  CALL heatCycle(gridSize, before, after, maxDT)

  IF (MOD(count, 1000) .eq. 0) THEN
    WRITE(*,*) "Now Processing ", count, "(st/nd/rd/th) iteration ..."
    !WRITE(*,*) "maxDT = ", maxDT
    !CALL printGrid(gridSize)
  END IF

  count = count + 1
END DO

!$acc update self(before)
!$acc end data

! Equilibrized Surface
WRITE(*,*) "maxDT = ", maxDT
! CALL printGrid(gridSize, after)

DEALLOCATE(before)
DEALLOCATE(after)

END PROGRAM laplace

