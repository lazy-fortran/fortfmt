program test_fortfmt
    !! The cases of `cases.txt`, and texts whose line ends or bytes matter.
    use fortfmt, only: format_lines, format_source, indentation_of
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
    call test_lines()
    print '(i0,a,i0,a)', passed, ' passed, ', failures, ' failed'
    if (failures > 0 .or. passed < 20) error stop 1

contains

    subroutine test_lines()
        !! `format_lines`: only the last statement, at the depth of what is before.
        character(len=*), parameter :: head = 'subroutine s'//nl//'    if (a) then'//nl
        character(len=*), parameter :: deep = 'module m'//nl//'contains'//nl// &
            'subroutine s'//nl//'  integer::k'//nl//'  do k=1,2'//nl

        call expect_lines('the lines before stay', head//'b=1', 3, 'b = 1', 3, 8, 8)
        call expect_lines('behind a head', head, 3, '', 3, 0, 8)
        call expect_lines('a head', 'do i=1,3', 1, 'do i = 1, 3', 1, 0, 4)
        call expect_lines('end of a block', head//'        end if', 3, 'end if', 3, 4, 4)
        call expect_lines('no end of a block', head//'    endpoint', 3, 'endpoint', 3, 8, 8)
        call expect_lines('own style', deep//'k=2', 6, 'k = 2', 6, 4, 4)
        call expect_lines('own style, end', deep//'    k = 2'//nl//'end do', 7, 'end do', 7, 2, 2)
        call expect_lines('too many blanks in the first line', 'program p'//nl//'        i', 2, &
            'i', 2, 4, 4)
        call expect_lines('two blanks in the first line', 'program p'//nl//'  i'//nl//'  j', 2, &
            'i'//nl//'    j', 2, 4, 4)
        call expect_width('two blanks', deep, 2)
        call expect_width('a level of 3', 'program p'//nl//'do i=1,2'//nl//'   j=i'//nl//'end do', 3)
        call expect_width('nothing indented', 'program p'//nl//'i=1', 0)
        call expect_lines('the whole statement', 'x=f(1, &'//nl//'2)', 2, &
            'x = f(1, &'//nl//'    2)', 1, 0, 0)
        call expect_lines('continued already', 'x=1+ &', 1, 'x = 1+ &', 1, 0, 4)
        call expect_lines('open parenthesis', 'call f(a,', 1, 'call f(a, &', 1, 0, 4)
        call expect_lines('open parenthesis again', 'call f(a, &'//nl//'        b,', 2, &
            'call f(a, &'//nl//'        b, &', 1, 0, 8)
        call expect_lines('open operator', 'x = a .and. ! why', 1, 'x = a .and. & ! why', 1, 0, 4)
        call expect_lines('open product', 'x = a *', 1, 'x = a * &', 1, 0, 4)
        call expect_lines('a star that ends', 'print *', 1, 'print *', 1, 0, 0)
        call expect_lines('open text', 'print *, "a', 1, 'print *, "a', 1, 0, 0)
        call expect_lines('two statements', 'a=1; b=2', 1, 'a = 1; b = 2', 1, 0, 0)
        call expect_lines('too long', 'call long_name(first_argument, second_argument)', 1, &
            'call long_name(first_argument, &'//nl//'    second_argument)', 1, 0, 0)
        call expect_lines('comment', head//'! note', 3, '! note', 3, 8, 8)
    end subroutine test_lines

    subroutine expect_width(name, source, width)
        character(len=*), intent(in) :: name, source
        integer, intent(in) :: width
        character(len=20) :: number, wanted

        write (number, '(i0)') indentation_of(source)
        write (wanted, '(i0)') width
        call check('indentation, '//name, trim(number), trim(wanted))
    end subroutine expect_width

    subroutine expect_lines(name, source, line, expected, first, lead, next)
        !! The first line of the result has `lead` blanks more than `expected`.
        character(len=*), intent(in) :: name, source, expected
        integer, intent(in) :: line, first, lead, next
        character(len=:), allocatable :: formatted, error
        character(len=20) :: numbers, wanted
        integer :: from, next_lead

        from = line
        call format_lines(source, from, formatted, next_lead, error, line_length=40, &
            continue_open=.true.)
        call check(name//': '//error, formatted, repeat(' ', lead)//expected)
        write (numbers, '(2(i0,1x))') from, next_lead
        write (wanted, '(2(i0,1x))') first, next
        call check(name//', first line and next indentation', trim(numbers), trim(wanted))
    end subroutine expect_lines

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
