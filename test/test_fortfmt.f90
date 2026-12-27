program test_fortfmt
    !! The cases of `cases.txt`, and texts whose line ends or bytes matter.
    use fortfmt, only: format_source
    implicit none
    character(len=1), parameter :: nl = achar(10), cr = achar(13)
    integer :: failures, passed

    failures = 0
    passed = 0
    call run_cases('test/cases.txt')
    call expect('empty', '', '', 0, 132)
    call expect('no line end', 'x=1', 'x = 1'//nl, 0, 132)
    call expect('line ends of Windows', 'if (a) then'//cr//nl//'b=1, & '//cr//nl//'2 !c'//cr// &
        nl//cr//nl//'end if'//cr//nl, 'if (a) then'//cr//nl//'    b = 1, &'//cr//nl// &
        '        2 !c'//cr//nl//cr//nl//'end if'//cr//nl, 4, 132)
    call expect('mark of UTF-8', char(239)//char(187)//char(191)//'x=1'//nl, &
        char(239)//char(187)//char(191)//'x = 1'//nl, 0, 132)
    call expect('Hollerith constant with a blank', 'x=1H '//nl, 'x = 1H '//nl, 0, 132)
    call expect_error('fixed form', '!$fo language(1977) form(fixed)'//nl//'      x=1'//nl)
    print '(i0,a,i0,a)', passed, ' passed, ', failures, ' failed'
    if (failures > 0 .or. passed < 20) error stop 1

contains

    subroutine run_cases(path)
        character(len=*), intent(in) :: path
        character(len=200) :: line, name
        character(len=:), allocatable :: source, formatted
        integer :: unit, status, width, limit
        logical :: is_result

        open (newunit=unit, file=path, status='old', action='read')
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) error stop 'no cases'
            if (line(:3) == '===') exit
        end do
        do while (status == 0)
            name = line(5:)
            width = setting(name, ' i=', 0)
            limit = setting(name, ' l=', 132)
            source = ''
            formatted = ''
            is_result = .false.
            do
                call read_line(unit, line, status, source, formatted, is_result)
                if (status /= 0 .or. line(:3) == '===') exit
            end do
            if (.not. is_result) formatted = source
            ! The empty line in front of the next case.
            formatted = formatted(:len(formatted) - 1)
            if (.not. is_result) source = formatted
            call expect(trim(name), source, formatted, width, limit)
        end do
        close (unit)
    end subroutine run_cases

    subroutine read_line(unit, line, status, source, formatted, is_result)
        integer, intent(in) :: unit
        character(len=*), intent(out) :: line
        integer, intent(out) :: status
        character(len=:), allocatable, intent(inout) :: source, formatted
        logical, intent(inout) :: is_result
        integer :: length

        read (unit, '(a)', iostat=status, advance='no', size=length) line
        if (is_iostat_eor(status)) status = 0
        if (status /= 0 .or. line(:3) == '===') return
        if (line == '---') then
            is_result = .true.
        else if (is_result) then
            formatted = formatted//line(:length)//nl
        else
            source = source//line(:length)//nl
        end if
    end subroutine read_line

    integer function setting(name, key, default) result(n)
        character(len=*), intent(in) :: name, key
        integer, intent(in) :: default

        n = default
        if (index(name, key) > 0) read (name(index(name, key) + 3:), *) n
    end function setting

    subroutine expect(name, source, expected, width, limit)
        character(len=*), intent(in) :: name, source, expected
        integer, intent(in) :: width, limit
        character(len=:), allocatable :: formatted, again, error

        call format_source(source, formatted, error, width, limit)
        call check(name//': '//error, formatted, expected)
        call format_source(formatted, again, error, width, limit)
        call check(name//', second pass: '//error, again, formatted)
    end subroutine expect

    subroutine expect_error(name, source)
        character(len=*), intent(in) :: name, source
        character(len=:), allocatable :: formatted, error

        call format_source(source, formatted, error)
        call check(name, formatted, source)
        if (len(error) == 0) call check(name, 'no error', '')
    end subroutine expect_error

    subroutine check(name, text, expected)
        character(len=*), intent(in) :: name, text, expected

        if (text == expected .and. len(text) == len(expected)) then
            passed = passed + 1
            return
        end if
        failures = failures + 1
        print '(a)', 'FAIL '//name, text, '--- instead of', expected
    end subroutine check
end program test_fortfmt

subroutine put_error_byte(byte)
    integer, intent(in) :: byte
    if (byte < 0) return
end subroutine put_error_byte
