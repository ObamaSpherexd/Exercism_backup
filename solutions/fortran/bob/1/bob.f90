module bob
  implicit none
contains

  function hey(statement)
    character(100) :: hey
    character(len=*), intent(in) :: statement
    logical :: is_question, is_yelling, has_letter, all_upper
    integer :: i, n, last_pos
    character(1) :: c

    n = len(statement)
    last_pos = 0
    do i = n, 1, -1
      c = statement(i:i)
      if (c /= ' ' .and. c /= char(9) .and. c /= char(10) .and. c /= char(13)) then
        last_pos = i
        exit
      end if
    end do

    if (last_pos == 0) then
      hey = "Fine. Be that way!"
      return
    end if

    is_question = (statement(last_pos:last_pos) == '?')

    has_letter = .false.
    all_upper = .true.
    do i = 1, last_pos
      c = statement(i:i)
      if (c >= 'a' .and. c <= 'z') then
        all_upper = .false.
        has_letter = .true.
      else if (c >= 'A' .and. c <= 'Z') then
        has_letter = .true.
      end if
    end do
    is_yelling = has_letter .and. all_upper

    if (is_yelling .and. is_question) then
      hey = "Calm down, I know what I'm doing!"
    else if (is_yelling) then
      hey = "Whoa, chill out!"
    else if (is_question) then
      hey = "Sure."
    else
      hey = "Whatever."
    end if
  end function hey

end module bob