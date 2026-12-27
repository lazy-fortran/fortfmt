module fortfmt_nesting
    !! Depth of nesting, from the words at the beginning of each statement. No
    !! tree is needed, so a source that is not finished has a depth as well.
    use fortran_tokens, only: k_dotted, k_end, k_integer, k_name, k_symbol, spelling, &
        statement, symbol_code, token, tokens
    implicit none
    private
    public :: open_nesting, enter_statement, depth_now, statement_depth
    public :: start_branch, next_branch, end_branch
    public :: word, is_symbol, condition_end

    integer, parameter :: other = 1, selection = 2, labelled_loop = 3, &
        interfaces = 4
    integer, parameter :: limit = 1000

    type :: level_t
        integer :: kind = other
        integer :: label = 0
    end type level_t

    type :: branch_t
        integer :: depth = 0
        type(level_t) :: level(limit)
    end type branch_t

    type(level_t) :: level(limit)
    type(branch_t), allocatable :: branch(:)
    integer :: depth_now       !! of the next statement
    integer :: statement_depth !! of the statement entered last
    integer :: branches

contains

    subroutine open_nesting()
        depth_now = 0
        statement_depth = 0
        branches = 0
        if (.not. allocated(branch)) allocate (branch(20))
    end subroutine open_nesting

    subroutine start_branch()
        !! `#if`: each branch up to `#endif` starts at the same depth.
        branches = branches + 1
        if (branches > size(branch)) return
        branch(branches)%depth = depth_now
        branch(branches)%level(:depth_now) = level(:depth_now)
    end subroutine start_branch

    subroutine next_branch()
        if (branches < 1 .or. branches > size(branch)) return
        depth_now = branch(branches)%depth
        level(:depth_now) = branch(branches)%level(:depth_now)
    end subroutine next_branch

    subroutine end_branch()
        branches = max(0, branches - 1)
    end subroutine end_branch

    subroutine enter_statement(s)
        integer, intent(in) :: s
        integer :: first, behind, label
        logical :: is_closed

        first = statement_start(s)
        behind = statement_end(s)
        label = statement(s)%label
        is_closed = .false.
        if (label > 0 .and. (is_word(first, 'continue') .or. is_word(first, 'end'))) &
            call close_loops(label, is_closed)
        statement_depth = depth_now
        if (is_assignment(first, behind)) then
            continue
        else if (is_word(first, 'end')) then
            if (is_word(first + 1, 'file')) return
            if (.not. is_closed) call close_level()
            statement_depth = depth_now
        else if (continues_construct(first, behind)) then
            statement_depth = max(0, depth_now - 1)
        else if (opens_selection(first)) then
            call open_level(selection)
        else if (is_word(first, 'do') .and. is_kind(first + 1, k_integer)) then
            call open_level(labelled_loop, token(first + 1)%value)
        else if (is_word(first, 'interface') .or. (is_word(first, 'abstract') .and. &
            is_word(first + 1, 'interface'))) then
            call open_level(interfaces)
        else if (opens_level(first, behind)) then
            call open_level(other)
        end if
        if (label > 0 .and. .not. is_closed) call close_loops(label, is_closed)
    end subroutine enter_statement

    subroutine open_level(kind, label)
        integer, intent(in) :: kind
        integer, intent(in), optional :: label

        if (depth_now == limit) return
        depth_now = depth_now + 1
        level(depth_now)%kind = kind
        level(depth_now)%label = 0
        if (present(label)) level(depth_now)%label = label
    end subroutine open_level

    subroutine close_level()
        depth_now = max(0, depth_now - 1)
    end subroutine close_level

    subroutine close_loops(label, is_closed)
        !! Several loops can end at the same label.
        integer, intent(in) :: label
        logical, intent(inout) :: is_closed

        do while (depth_now > 0)
            if (level(depth_now)%kind /= labelled_loop) exit
            if (level(depth_now)%label /= label) exit
            call close_level()
            is_closed = .true.
        end do
    end subroutine close_loops

    logical function continues_construct(t, behind) result(r)
        !! `else`, `case`, `contains` and the like, at the depth of the construct.
        integer, intent(in) :: t, behind

        r = is_word(t, 'else') .or. is_word(t, 'elsewhere')
        if (is_word(t, 'contains')) r = t + 1 == behind
        if (r .or. depth_now == 0) return
        if (level(depth_now)%kind /= selection) return
        r = is_word(t, 'case')
        if (is_word(t, 'type')) r = is_word(t + 1, 'is')
        if (is_word(t, 'class')) r = is_word(t + 1, 'is') .or. is_word(t + 1, 'default')
        if (is_word(t, 'rank')) r = is_symbol(t + 1, '(') .or. is_word(t + 1, 'default')
    end function continues_construct

    logical function opens_selection(t) result(r)
        integer, intent(in) :: t

        r = .false.
        if (.not. is_word(t, 'select')) return
        r = is_word(t + 1, 'case') .or. is_word(t + 1, 'type') .or. is_word(t + 1, 'rank')
    end function opens_selection

    logical function opens_level(t, behind) result(r)
        integer, intent(in) :: t, behind

        r = .false.
        if (.not. is_kind(t, k_name)) return
        select case (word(t))
        case ('do', 'associate', 'critical', 'submodule', 'program')
            r = .true.
        case ('block')
            r = t + 1 == behind .or. is_word(t + 1, 'data')
        case ('if')
            r = is_word(behind - 1, 'then') .and. behind - 1 == condition_end(t + 1)
        case ('where', 'forall')
            r = condition_end(t + 1) == behind
        case ('change')
            r = is_word(t + 1, 'team')
        case ('enum')
            r = is_symbol(t + 1, ',')
        case ('enumeration')
            r = is_word(t + 1, 'type')
        case ('type')
            r = is_symbol(t + 1, ',') .or. is_symbol(t + 1, ':', ':') .or. &
                (is_kind(t + 1, k_name) .and. t + 2 == behind)
            if (.not. r) r = is_procedure_head(t, behind)
            ! type name(k): a type with parameters
            if (.not. r .and. is_kind(t + 1, k_name) .and. is_symbol(t + 2, '(')) &
                r = condition_end(t + 2) == behind
        case ('module')
            r = is_kind(t + 1, k_name) .and. t + 2 == behind
            if (is_word(t + 1, 'procedure')) then
                ! In an interface it only names a procedure.
                r = t + 3 == behind
                if (depth_now > 0) r = r .and. level(depth_now)%kind /= interfaces
            else if (.not. r) then
                r = is_procedure_head(t, behind)
            end if
        case default
            r = is_procedure_head(t, behind)
        end select
    end function opens_level

    logical function is_procedure_head(first, behind) result(r)
        !! Prefixes and a type, then `function` or `subroutine` and a name.
        integer, intent(in) :: first, behind
        integer :: t

        r = .false.
        t = first
        do while (t < behind)
            if (.not. is_kind(t, k_name)) then
                if (.not. is_symbol(t, '*')) return
                t = t + 1
                if (is_kind(t, k_integer)) t = t + 1
            else
                select case (word(t))
                case ('function', 'subroutine')
                    r = is_kind(t + 1, k_name)
                    return
                case ('pure', 'impure', 'elemental', 'recursive', 'non_recursive', 'module', &
                    'simple', 'integer', 'real', 'complex', 'logical', 'character', 'double', &
                    'precision', 'type', 'class', 'attributes')
                    t = t + 1
                case default
                    return
                end select
            end if
            if (is_symbol(t, '(')) t = condition_end(t)
        end do
    end function is_procedure_head

    logical function is_assignment(first, behind) result(r)
        !! No word is reserved: `block = 1` and `do(2) = x` are assignments.
        integer, intent(in) :: first, behind
        integer :: t

        r = .false.
        if (.not. is_kind(first, k_name)) return
        t = first + 1
        do while (t < behind)
            if (is_symbol(t, '(')) then
                t = condition_end(t)
            else if (is_symbol(t, '%') .and. is_kind(t + 1, k_name)) then
                t = t + 2
            else
                exit
            end if
        end do
        r = is_symbol(t, '=') .or. is_symbol(t, '=', '>')
    end function is_assignment

    integer function condition_end(first) result(t)
        !! Behind the parenthesis that belongs to the one at `first`.
        integer, intent(in) :: first
        integer :: depth

        t = first
        depth = 0
        do while (t <= tokens .and. .not. is_kind(t, k_end))
            if (is_symbol(t, '(')) depth = depth + 1
            if (is_symbol(t, ')')) depth = depth - 1
            t = t + 1
            if (depth == 0) return
        end do
    end function condition_end

    integer function statement_start(s) result(t)
        !! Behind the name of a construct, `outer: do`.
        integer, intent(in) :: s

        t = statement(s)%first
        if (is_kind(t, k_name) .and. is_symbol(t + 1, ':')) t = t + 2
    end function statement_start

    integer function statement_end(s) result(t)
        integer, intent(in) :: s

        t = statement(s)%first
        do while (.not. is_kind(t, k_end))
            t = t + 1
        end do
    end function statement_end

    logical function is_kind(t, kind) result(r)
        integer, intent(in) :: t, kind

        r = .false.
        if (t >= 1 .and. t <= tokens) r = token(t)%kind == kind
    end function is_kind

    logical function is_symbol(t, a, b) result(r)
        integer, intent(in) :: t
        character(len=1), intent(in) :: a
        character(len=1), intent(in), optional :: b

        r = .false.
        if (.not. is_kind(t, k_symbol)) return
        if (present(b)) then
            r = token(t)%value == symbol_code(a, b)
        else
            r = token(t)%value == symbol_code(a, ' ')
        end if
    end function is_symbol

    logical function is_word(t, text) result(r)
        integer, intent(in) :: t
        character(len=*), intent(in) :: text

        r = .false.
        if (is_kind(t, k_name)) r = word(t) == text
    end function is_word

    function word(t) result(text)
        !! A name or a dotted operator in lower case. Longer ones are no keywords.
        integer, intent(in) :: t
        character(len=16) :: text
        integer :: i, first, length

        text = ''
        if (token(t)%kind /= k_name .and. token(t)%kind /= k_dotted) return
        first = spelling%first(token(t)%value)
        length = spelling%first(token(t)%value + 1) - first
        if (length > len(text)) return
        do i = 1, length
            text(i:i) = spelling%text%c(first + i - 1)
        end do
    end function word

end module fortfmt_nesting
