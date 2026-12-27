module fortfmt
    !! Formats Fortran source in free form: indentation, blanks between tokens
    !! and the break of lines that are too long. Words, their order, upper and
    !! lower case, blank lines and comments stay. Two or more blanks between
    !! tokens stay too, because somebody has aligned something with them.
    !!
    !! The tokens of FortFront are module variables: one text at a time.
    use buffers, only: buffer, open_buffer, put_text
    use comments, only: comment, comment_count, find_comments
    use fortfmt_nesting, only: condition_end, depth_now, end_branch, enter_statement, &
        is_symbol, next_branch, open_nesting, start_branch, statement_depth, word
    use fortran_tokens, only: k_boz, k_dotted, k_end, k_format, k_integer, k_name, k_real, &
        k_symbol, k_text, read_tokens, spelling, statement, statements, token, tokens
    use names, only: open_names
    implicit none
    private
    public :: format_source

    character(len=1), parameter :: newline = achar(10), return_key = achar(13), tab = achar(9)
    character(len=3), parameter :: utf8_mark = char(239)//char(187)//char(191)

    integer, parameter :: keep = -1 !! the blanks between two tokens as they are

    integer, allocatable :: depth(:) !! parentheses open behind each token

    type :: saved_token_t
        integer :: kind = 0, value = 0, suffix = 0
        integer :: length = 0 !! of a text, format or number
        integer :: sum = 0    !! of its characters, by place
    end type saved_token_t

contains

    subroutine format_source(source, formatted, error, indentation, line_length)
        !! `error` is empty, or gives the reason why `formatted` is `source`.
        character(len=*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: formatted, error
        integer, intent(in), optional :: indentation !! 0, the default: that of the source
        integer, intent(in), optional :: line_length !! without comments, default 132, 0: any

        type(saved_token_t), allocatable :: before(:), after(:)
        type(buffer) :: words, output
        character(len=:), allocatable :: text, first_line, comments_before, comments_after
        integer :: width, limit, first
        logical :: has_return

        error = ''
        first = 1
        if (index(source, utf8_mark) == 1) first = 4
        text = source(first:)
        first_line = text(:max(0, index(text//newline, newline) - 1))
        if (index(first_line, '!$fo') > 0 .and. index(first_line, 'form(fixed)') > 0) then
            formatted = source
            error = 'fixed form is not formatted yet'
            return
        end if
        has_return = index(first_line, return_key) > 0
        if (len(text) > 0) then
            if (text(len(text):) /= newline) text = text//newline
        end if

        width = 0
        if (present(indentation)) width = max(0, indentation)
        limit = 132
        if (present(line_length)) limit = line_length
        call read_source(text, words)
        call save_tokens(text, words, before, comments_before)
        if (width == 0) width = own_width(text)
        call open_buffer(output, len(text) + len(text)/4 + 100)
        call write_lines(text, width, limit, has_return, output)
        call take_text(output, source(:first - 1), formatted)

        text = formatted(first:)
        call read_source(text, words)
        call save_tokens(text, words, after, comments_after)
        if (size(before) /= size(after)) then
            error = 'the formatted source would have other tokens'
        else if (any(before%kind /= after%kind .or. before%value /= after%value .or. &
            before%suffix /= after%suffix .or. before%length /= after%length .or. &
            before%sum /= after%sum)) then
            error = 'the formatted source would have other tokens'
        else if (comments_before /= comments_after) then
            error = 'the formatted source would have other comments'
        end if
        if (len(error) > 0) formatted = source
    end subroutine format_source

    subroutine read_source(text, source)
        character(len=*), intent(in) :: text
        type(buffer), intent(out) :: source !! read_tokens joins words in it

        type(buffer) :: original
        logical, save :: is_open = .false.

        if (.not. is_open) call open_names(spelling)
        is_open = .true.
        ! read_tokens looks at the characters behind the end.
        call open_buffer(source, len(text) + 10)
        call put_text(source, text//repeat(newline, 4))
        call open_buffer(original, len(text) + 10)
        call put_text(original, text//repeat(newline, 4))
        source%length = len(text) + 1
        original%length = len(text) + 1
        call read_tokens(source)
        call find_comments(original)
        call find_depths()
    end subroutine read_source

    subroutine find_depths()
        integer :: t, open_now

        if (allocated(depth)) deallocate (depth)
        allocate (depth(tokens))
        open_now = 0
        do t = 1, tokens
            if (is_symbol(t, '(') .or. is_symbol(t, '{')) open_now = open_now + 1
            if (is_symbol(t, ')') .or. is_symbol(t, '}')) open_now = open_now - 1
            if (token(t)%kind == k_end) open_now = 0
            depth(t) = open_now
        end do
    end subroutine find_depths

    subroutine save_tokens(text, source, saved, all_comments)
        character(len=*), intent(in) :: text
        type(buffer), intent(in) :: source
        type(saved_token_t), allocatable, intent(out) :: saved(:)
        character(len=:), allocatable, intent(out) :: all_comments

        integer :: t, i, k, length, behind
        logical :: goes_on

        allocate (saved(tokens))
        do t = 1, tokens
            saved(t)%kind = token(t)%kind
            saved(t)%value = token(t)%value
            saved(t)%suffix = token(t)%suffix
            if (token(t)%kind == k_name .or. token(t)%kind == k_symbol) cycle
            behind = min(len(text) + 1, token(t)%place + token(t)%length)
            goes_on = any(source%c(token(t)%place:behind - 1) == newline)
            do i = token(t)%place, behind - 1
                ! Blanks between the lines of a text may change.
                if (goes_on .and. (is_blank(source%c(i)) .or. source%c(i) == newline)) cycle
                saved(t)%length = saved(t)%length + 1
                saved(t)%sum = mod(31*saved(t)%sum + ichar(source%c(i)), 16777213)
            end do
        end do
        length = 0
        do i = 1, comment_count
            length = length + comment(i)%length + 1
        end do
        allocate (character(len=length) :: all_comments)
        k = 1
        do i = 1, comment_count
            length = comment(i)%length
            all_comments(k:k + length) = &
                text(comment(i)%place:comment(i)%place + length - 1)//newline
            k = k + length + 1
        end do
    end subroutine save_tokens

    subroutine take_text(output, mark, text)
        type(buffer), intent(in) :: output
        character(len=*), intent(in) :: mark
        character(len=:), allocatable, intent(out) :: text

        integer :: i

        allocate (character(len=len(mark) + output%length) :: text)
        text(:len(mark)) = mark
        do i = 1, output%length
            text(len(mark) + i:len(mark) + i) = output%c(i)
        end do
    end subroutine take_text

    integer function own_width(text) result(width)
        !! The step most statements in the first level have, 4 without any.
        character(len=*), intent(in) :: text

        integer :: s, first, lead, count(8)

        count = 0
        call open_nesting()
        do s = 1, statements
            call enter_statement(s)
            if (statement_depth /= 1 .or. token(statement(s)%first)%place > len(text)) cycle
            first = line_start(text, token(statement(s)%first)%place)
            lead = leading_blanks(text(first:)) + 1
            if (first + lead - 1 /= token(statement(s)%first)%place) cycle
            lead = lead - 1
            if (lead >= 1 .and. lead <= 8) count(lead) = count(lead) + 1
        end do
        width = 4
        if (any(count > 0)) width = maxloc(count, dim=1)
    end function own_width

    subroutine write_lines(text, width, limit, has_return, output)
        character(len=*), intent(in) :: text
        integer, intent(in) :: width, limit
        logical, intent(in) :: has_return
        type(buffer), intent(inout) :: output

        character(len=:), allocatable :: line, line_code, tail
        integer :: first, last, start, behind, t, s, c, lead, old_lead, head_lead, head_indent
        integer :: label_length
        logical :: continues, is_macro

        t = 1
        s = 1
        c = 1
        head_lead = 0
        head_indent = 0
        continues = .false.
        is_macro = .false.
        first = 1
        call open_nesting()
        do while (first <= len(text))
            last = first + index(text(first:), newline) - 2
            start = first + verify_blank(text(first:last))
            behind = last + 1
            tail = ''
            ! t: the first token that ends in this line or behind it.
            do while (t < tokens)
                if (token_end(text, t) > first) exit
                t = t + 1
            end do
            do while (s <= statements)
                if (token(statement(s)%first)%place >= first) exit
                s = s + 1
            end do
            do while (c <= comment_count)
                if (comment(c)%place >= first) exit
                c = c + 1
            end do
            if (c <= comment_count) then
                if (comment(c)%place <= last) then
                    behind = comment(c)%place
                    tail = text(behind:behind + comment(c)%length - 1)
                end if
            end if

            if (start <= last .and. behind > start) then
                if (text(start:start) == '!') then ! between the lines of a text
                    behind = start
                    tail = trimmed(text(start:last))
                end if
            end if

            if (start > last) then
                line = ''
                is_macro = .false.
            else if (is_macro .or. is_preprocessor_line(c, start)) then
                line = trimmed(text(first:last))
                if (.not. is_macro) call follow_branches(line)
                is_macro = line(len(line):) == '\'
            else if (is_inside_token(text, t, first, start)) then
                line = text(first:last)
                if (line(len(line):) == return_key) line = line(:len(line) - 1)
                line_code = trimmed(text(first:behind - 1))
                continues = index(line_code, '&', back=.true.) == len(line_code) .and. &
                    len(line_code) > 0
            else
                old_lead = leading_blanks(text(first:last))
                label_length = 0
                if (continues) then
                    lead = head_indent + max(width, old_lead - head_lead)
                else if (start == behind) then
                    lead = depth_now*width
                else
                    label_length = verify(text(start:last)//' ', '0123456789') - 1
                    if (token(t)%place == start) label_length = 0
                end if
                call follow_statements(s, last, lead, width, continues .or. start == behind)
                if (start == behind) then
                    line = repeat(' ', lead)//tail
                else
                    if (.not. continues) then
                        head_lead = old_lead
                        if (label_length > 0) then
                            line = text(start:start + label_length - 1)
                            start = start + label_length
                            start = start + verify_blank(text(start:last))
                            head_lead = leading_blanks(text(first:last)) + start - first - old_lead
                            line = line//repeat(' ', max(1, lead - label_length))
                        else
                            line = repeat(' ', lead)
                        end if
                        head_indent = len(line)
                    else
                        line = repeat(' ', lead)
                    end if
                    call put_code(text, start, behind, t, line, tail, limit, &
                        min(lead, head_indent) + width, continues, has_return, output)
                end if
            end if
            if (has_return) line = line//return_key
            call put_text(output, line//newline)
            first = last + 2
        end do
    end subroutine write_lines

    subroutine follow_statements(s, last, lead, width, keeps_lead)
        !! Every statement that starts in this line. The first one gives the lead.
        integer, intent(in) :: s, last, width
        integer, intent(inout) :: lead
        logical, intent(in) :: keeps_lead

        integer :: i
        logical :: is_first

        is_first = .not. keeps_lead
        if (is_first) lead = depth_now*width
        do i = s, statements
            if (token(statement(i)%first)%place > last) exit
            if (token(statement(i)%first)%kind == k_end) cycle
            call enter_statement(i)
            if (is_first) lead = statement_depth*width
            is_first = .false.
        end do
    end subroutine follow_statements

    subroutine put_code(text, start, behind, first_token, line, tail, limit, next_lead, &
            continues, has_return, output)
        !! Appends the code from `start` to `behind` and the comment `tail` to
        !! `line`. Writes the front parts of a line that is too long.
        character(len=*), intent(in) :: text, tail
        integer, intent(in) :: start, behind, first_token, limit, next_lead
        character(len=:), allocatable, intent(inout) :: line
        logical, intent(inout) :: continues
        logical, intent(in) :: has_return
        type(buffer), intent(inout) :: output

        integer, allocatable :: place(:), rank(:)
        integer :: t, i, code_end, gap, blanks, shift, breaks, old_length

        code_end = behind - 1
        do while (code_end > start)
            if (.not. is_blank(text(code_end:code_end))) exit
            code_end = code_end - 1
        end do
        old_length = len(line)
        allocate (place(code_end - start + 2), rank(code_end - start + 2))
        breaks = 0
        i = start
        t = first_token
        do while (t < tokens)
            if (token_end(text, t) > start) exit
            t = t + 1
        end do
        do while (t < tokens)
            if (token_end(text, t) > behind .or. token_start(text, t) > code_end) exit
            if (token(t)%kind == k_end) then
                t = t + 1
                cycle
            end if
            line = line//text(i:token_end(text, t) - 1)
            i = token_end(text, t)
            gap = token_start(text, t + 1) - i
            if (token(t + 1)%kind == k_end .or. i + gap > code_end) gap = -1
            if (gap >= 0) then
                if (verify_blank(text(i:i + gap - 1)) == gap) then
                    blanks = wanted_blanks(t)
                    if (blanks == keep .or. gap > 1) blanks = gap
                    if (break_rank(t) > 0) then
                        breaks = breaks + 1
                        place(breaks) = len(line)
                        rank(breaks) = break_rank(t)
                    end if
                    line = line//repeat(' ', blanks)
                    i = i + gap
                end if
            else if (i == code_end .and. text(i:i) == '&' .and. token(t)%kind /= k_text) then
                line = line//' '
            end if
            t = t + 1
        end do
        code_end = max(code_end, i - 1) ! 1H and a blank
        if (i <= code_end) line = line//text(i:code_end)
        continues = text(code_end:code_end) == '&'
        shift = len(line) - old_length - (code_end - start + 1)

        if (limit > 0) call break_line(line, place(:breaks), rank(:breaks), limit, next_lead, &
            has_return, output)
        if (len(tail) == 0) return
        ! A comment behind the code stays in its column if there is room.
        gap = behind - 1 - code_end
        line = line//repeat(' ', max(1, gap - max(0, shift)))//tail
    end subroutine put_code

    subroutine break_line(line, place, rank, limit, lead, has_return, output)
        character(len=:), allocatable, intent(inout) :: line
        integer, intent(inout) :: place(:)
        integer, intent(in) :: rank(:), limit, lead
        logical, intent(in) :: has_return
        type(buffer), intent(inout) :: output

        integer :: i, best, cut, least
        character(len=:), allocatable :: rest

        do while (len(line) > limit)
            best = 0
            least = verify(line, ' ') + (limit - verify(line, ' '))/3
            do i = 1, size(place)
                if (place(i) < least .or. place(i) > limit - 2) cycle
                if (best > 0) then
                    if (rank(i) > rank(best)) cycle
                end if
                best = i
            end do
            if (best == 0) return
            cut = place(best)
            rest = adjustl(line(cut + 1:))
            rest = rest(:len_trim(rest))
            place = place - (len_trim(line) - len(rest)) + lead
            line = line(:cut)//' &'
            if (has_return) line = line//return_key
            call put_text(output, line//newline)
            line = repeat(' ', lead)//rest
        end do
    end subroutine break_line

    integer function wanted_blanks(t) result(blanks)
        !! Between token t and the next one.
        !! Arithmetic operators stay, their blanks show the order of evaluation.
        integer, intent(in) :: t

        blanks = keep
        if (token(t)%kind == k_format .or. token(t + 1)%kind == k_format) return
        if (is_symbol(t, '(')) then
            ! ( / with a blank is not the beginning of an array
            if (.not. starts_with_slash(t + 1)) blanks = 0
        else if (is_symbol(t + 1, ')')) then
            if (.not. starts_with_slash(t)) blanks = 0
        else if (is_symbol(t + 1, ',')) then
            if (.not. is_symbol(t, ',')) blanks = 0
        else if (is_symbol(t, ',')) then
            blanks = 1
        else if (is_spaced(t) .or. is_spaced(t + 1)) then
            blanks = 1
        else if (is_head_word(t)) then
            blanks = 1
        else if (is_symbol(t, ')') .and. depth(t) == 0) then
            if (ends_condition(t)) blanks = 1
        end if
    end function wanted_blanks

    logical function is_spaced(t) result(r)
        integer, intent(in) :: t

        r = .false.
        if (token(t)%kind == k_dotted) then
            select case (word(t))
            case ('and', 'or', 'not', 'eqv', 'neqv', 'eq', 'ne', 'lt', 'le', 'gt', 'ge')
                r = .true.
            end select
        else if (token(t)%kind == k_symbol) then
            r = is_symbol(t, '=', '>') .or. is_symbol(t, '=', '=') .or. &
                is_symbol(t, '/', '=') .or. is_symbol(t, '<') .or. is_symbol(t, '<', '=') .or. &
                is_symbol(t, '>') .or. is_symbol(t, '>', '=')
            if (depth(t) == 0) r = r .or. is_symbol(t, '=') .or. is_symbol(t, ':', ':')
        end if
    end function is_spaced

    logical function is_head_word(t) result(r)
        !! `if (`, `while (`, `only: `
        integer, intent(in) :: t

        r = .false.
        if (token(t)%kind == k_symbol) then
            if (t == 1) return
            if (is_symbol(t, ':') .and. token(t - 1)%kind == k_name) r = word(t - 1) == 'only'
            return
        end if
        if (token(t)%kind /= k_name .or. .not. is_symbol(t + 1, '(')) return
        select case (word(t))
        case ('if', 'while', 'where', 'forall', 'case', 'associate', 'is', 'rank', 'concurrent')
            r = heads_statement(t)
        case ('type')
            r = t > 1
            if (r) r = token(t - 1)%kind == k_name .and. word(t - 1) == 'select'
        end select
    end function is_head_word

    logical function heads_statement(t) result(r)
        !! Among the first words of a statement that is no assignment.
        integer, intent(in) :: t
        integer :: first, behind

        first = t
        do while (first > 1)
            if (token(first - 1)%kind /= k_name) exit
            first = first - 1
        end do
        r = first == 1
        if (.not. r) r = token(first - 1)%kind == k_end .or. is_symbol(first - 1, ':')
        if (.not. r) return
        behind = condition_end(t + 1)
        r = .not. (is_symbol(behind, '=') .or. is_symbol(behind, '%') .or. &
            is_symbol(behind, '=', '>') .or. is_symbol(behind, '('))
    end function heads_statement

    logical function ends_condition(t) result(r)
        !! The `)` of `if (...)` or `where (...)` with something behind it.
        integer, intent(in) :: t
        integer :: first

        r = .false.
        if (token(t + 1)%kind /= k_name) return
        first = t - 1
        do while (first > 1)
            if (depth(first - 1) == 0) exit
            first = first - 1
        end do
        if (first < 2) return
        select case (word(first - 1))
        case ('if', 'where', 'forall')
            r = heads_statement(first - 1)
        end select
    end function ends_condition

    integer function break_rank(t) result(rank)
        !! 0: no break behind token t. The lowest rank is taken first.
        integer, intent(in) :: t

        rank = 0
        if (token(t)%kind == k_dotted) then
            if (is_spaced(t) .and. word(t) /= 'not') rank = 4*depth(t) + 2
        else if (is_symbol(t, ',')) then
            rank = 4*depth(t) + 1
        else if (is_symbol(t, '+') .or. is_symbol(t, '-') .or. is_symbol(t, '/', '/')) then
            rank = 4*depth(t) + 3
        else if (is_symbol(t, '*')) then
            rank = 4*depth(t) + 4
        else if (is_symbol(t, '=') .and. depth(t) == 0) then
            rank = 100
        end if
    end function break_rank

    logical function starts_with_slash(t) result(r)
        integer, intent(in) :: t

        r = is_symbol(t, '/') .or. is_symbol(t, '/', '/') .or. is_symbol(t, '/', '=') .or. &
            is_symbol(t, '}')
    end function starts_with_slash

    integer function token_start(text, t) result(i)
        !! With the kind in front of a text and the letter in front of digits.
        character(len=*), intent(in) :: text
        integer, intent(in) :: t

        i = token(t)%place
        if (token(t)%kind == k_boz) i = i - 1
        if (token(t)%kind /= k_text .or. token(t)%suffix == 0) return
        do while (i > 1)
            if (.not. is_word_character(text(i - 1:i - 1))) exit
            i = i - 1
        end do
    end function token_start

    integer function token_end(text, t) result(i)
        !! Behind the token, with the kind of a number.
        character(len=*), intent(in) :: text
        integer, intent(in) :: t

        i = token(t)%place + token(t)%length
        if (token(t)%suffix == 0) return
        if (token(t)%kind /= k_integer .and. token(t)%kind /= k_real .and. &
            token(t)%kind /= k_dotted) return
        do while (i <= len(text))
            if (.not. is_word_character(text(i:i))) exit
            i = i + 1
        end do
    end function token_end

    logical function is_inside_token(text, t, first, start) result(r)
        !! A line that goes on with a text or format, without & in front, or that
        !! has a text without end: its blanks can belong to it.
        character(len=*), intent(in) :: text
        integer, intent(in) :: t, first, start
        integer :: i

        r = .false.
        if (token(t)%place < first) then
            r = (token(t)%kind == k_text .or. token(t)%kind == k_format .or. &
                token(t)%kind == k_boz) .and. text(start:start) /= '&' .and. text(start:start) /= '!'
            if (r) return
        end if
        do i = t, tokens
            if (token(i)%place >= first + index(text(first:), newline) - 1) exit
            if (token(i)%kind == k_symbol .and. token(i)%value == 0) r = .true.
        end do
    end function is_inside_token

    logical function is_preprocessor_line(c, start) result(r)
        integer, intent(in) :: c, start

        r = .false.
        if (c > comment_count) return
        r = comment(c)%is_preprocessor .and. comment(c)%place == start
    end function is_preprocessor_line

    subroutine follow_branches(line)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: directive

        directive = adjustl(line(index(line, '#') + 1:))
        if (index(directive, 'if') == 1) then
            call start_branch()
        else if (index(directive, 'el') == 1) then
            call next_branch()
        else if (index(directive, 'endif') == 1) then
            call end_branch()
        end if
    end subroutine follow_branches

    integer function line_start(text, place) result(i)
        character(len=*), intent(in) :: text
        integer, intent(in) :: place

        i = place
        do while (i > 1)
            if (text(i - 1:i - 1) == newline) exit
            i = i - 1
        end do
    end function line_start

    integer function leading_blanks(line) result(n)
        !! A tab goes to the next multiple of 8.
        character(len=*), intent(in) :: line
        integer :: i

        n = 0
        do i = 1, len(line)
            if (line(i:i) == ' ') then
                n = n + 1
            else if (line(i:i) == tab) then
                n = 8*(n/8 + 1)
            else
                exit
            end if
        end do
    end function leading_blanks

    integer function verify_blank(text) result(n)
        !! Number of blanks at the beginning.
        character(len=*), intent(in) :: text

        n = verify(text, ' '//tab//return_key) - 1
        if (n < 0) n = len(text)
    end function verify_blank

    function trimmed(line) result(text)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: text

        text = line(:verify(line, ' '//tab//return_key, back=.true.))
    end function trimmed

    logical function is_blank(c) result(r)
        character(len=1), intent(in) :: c
        r = c == ' ' .or. c == tab .or. c == return_key
    end function is_blank

    logical function is_word_character(c) result(r)
        character(len=1), intent(in) :: c
        r = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. &
            (c >= '0' .and. c <= '9') .or. c == '_' .or. c == '$'
    end function is_word_character

end module fortfmt
