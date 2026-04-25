module hamming
  implicit none
contains

  function compute(strand1, strand2, distance)
      character(*) :: strand1, strand2
      integer, intent(out) :: distance
      logical :: compute
      integer :: i, n

      if (len(strand1) /= len(strand2)) then
          distance = 0
          compute = .false.
          return
      end if

      n = len(strand1)
      distance = 0
      do i = 1, n
          if (strand1(i:i) /= strand2(i:i)) then
              distance = distance + 1
          end if
      end do

      compute = .true.

  end function compute

end module hamming
