program main
    !! Formats files in place, for tests and trials. `fo fmt` is the command.
    !! `fortfmt [-i WIDTH] [-l LENGTH] FILE...`
    use fortfmt, only: format_source
    implicit none
    character(len=:), allocatable :: source, formatted, error
    character(len=4096) :: argument
    integer :: i, unit, bytes, status, width, limit
    logical :: has_failed

    width = 0
    limit = 132
    has_failed = .false.
    i = 1
    do while (i <= command_argument_count())
        call get_command_argument(i, argument)
        i = i + 1
        if (argument == '-i' .or. argument == '-l') then
            if (argument == '-i') then
                call get_command_argument(i, argument)
                read (argument, *) width
            else
                call get_command_argument(i, argument)
                read (argument, *) limit
            end if
            i = i + 1
            cycle
        end if
        open (newunit=unit, file=trim(argument), access='stream', form='unformatted', &
            action='readwrite', status='old')
        inquire (unit=unit, size=bytes)
        if (allocated(source)) deallocate (source)
        allocate (character(len=bytes) :: source)
        read (unit) source
        call format_source(source, formatted, error, width, limit)
        if (len(error) > 0) then
            print '(3a)', trim(argument), ': ', error
            has_failed = .true.
        else if (formatted /= source .or. len(formatted) /= len(source)) then
            close (unit)
            open (newunit=unit, file=trim(argument), access='stream', form='unformatted', &
                action='write', status='replace', iostat=status)
            if (status /= 0) error stop 'cannot write'
            write (unit) formatted
        end if
        close (unit)
    end do
    if (has_failed) stop 1
end program main

subroutine put_error_byte(byte)
    !! FortFront writes its messages with it. The tokens have none.
    integer, intent(in) :: byte
    if (byte < 0) return
end subroutine put_error_byte
