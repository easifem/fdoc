module fdoc_markdown
!! The Markdown of doc comments, made ready for a Markdown site: FORD's file includes, aliases,
!! `[[name]]` links and admonitions are replaced, links between pages go to Markdown files, headings get
!! the ids that links use, and math is written with dollar signs. The rest of the text, and all code, is
!! left as it is, for the site generator to render.
!!
!! Documentation is rendered in parallel, so nothing here calls a function returning a deferred-length
!! string (see `example/slen_race.f90`).
use fdoc_util
use fdoc_buffer
use fdoc_progress, only: warn
use fdoc_settings, only: map_entry_t
implicit none
private

public :: markdown_to_markdown, markdown_options_t, dedent

character, parameter :: NL = achar(10)
character(len=*), parameter :: WORD_CHARS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'


abstract interface
    !> Find what a `[[...]]` link means.
    subroutine link_resolver(data, name, entity, child, child_entity, url, text, found)
        import
        class(*), intent(in) :: data                        !! what the resolver needs
        character(len=*), intent(in) :: name                !! the name
        character(len=*), intent(in) :: entity              !! its entity type, or `''`
        character(len=*), intent(in) :: child               !! the child's name, or `''`
        character(len=*), intent(in) :: child_entity        !! the child's entity type, or `''`
        character(len=:), allocatable, intent(out) :: url   !! the link
        character(len=:), allocatable, intent(out) :: text  !! the text to show
        logical, intent(out) :: found                       !! false if there is no such entity
    end subroutine link_resolver
end interface

type :: markdown_options_t
    !! What rendering depends on.
    type(map_entry_t), allocatable :: aliases(:)    !! the `|alias|` replacements
    character(len=:), allocatable :: base_path      !! where file include directives paths start from
    logical :: toc = .false.                        !! the `toc` extension: ids on headers
    procedure(link_resolver), pointer, nopass :: resolver => null() !! finds `[[...]]` links
    class(*), pointer :: resolver_data => null()    !! passed to `resolver`
end type markdown_options_t

type :: tree_t
    !! The state of one conversion.
    type(string_t), allocatable :: ids(:)       !! header ids used
end type tree_t

contains

!> Remove the leading whitespace that all non-blank lines of `lines` share.
subroutine dedent(lines)
    type(string_t), intent(inout) :: lines(:)   !! the lines
    integer :: k, common, at

    common = huge(common)
    do k = 1, size(lines)
        at = verify(lines(k)%s, ' '//achar(9))
        if (at > 0) common = min(common, at - 1)
    end do
    if (common == 0 .or. common == huge(common)) return
    do k = 1, size(lines)
        if (verify(lines(k)%s, ' '//achar(9)) == 0) then
            lines(k)%s = ''
        else
            lines(k)%s = lines(k)%s(common + 1:)
        end if
    end do
end subroutine dedent

!> Convert Markdown `source` to Markdown that needs nothing of FORD's or fdoc's to read: file includes,
!> aliases, `[[name]]` links and admonitions are replaced, links between pages go to Markdown files, and
!> math is written with dollar signs. The rest of the text and all code is left as it is.
subroutine markdown_to_markdown(source, options, markdown)
    character(len=*), intent(in) :: source                  !! the Markdown
    type(markdown_options_t), intent(in) :: options         !! what rendering depends on
    character(len=:), allocatable, intent(out) :: markdown  !! the result
    type(string_t), allocatable :: lines(:)
    type(buffer_t) :: b
    type(tree_t) :: t
    character(len=:), allocatable :: id, heading
    character :: mark
    integer :: k, at, n, open_fence, level

    allocate (t%ids(0))
    lines = split_lines(source)
    call normalize_lines(lines)
    call expand_file_includes(lines, options, 1)
    call admonition_lines(lines)
    if (allocated(options%aliases)) call substitute_aliases(lines, options%aliases)
    open_fence = 0
    mark = ' '
    do k = 1, size(lines)
        at = verify(lines(k)%s, ' ')
        n = 0
        if (at > 0) n = fence_length(lines(k)%s(at:))
        if (open_fence > 0) then
            if (n >= open_fence .and. len(strip(lines(k)%s(at + n:))) == 0) then
                if (lines(k)%s(at:at) == mark) open_fence = 0
            end if
        else if (n > 0) then
            open_fence = n
            mark = lines(k)%s(at:at)
        else if (strip(lines(k)%s) == '[TOC]') then
            lines(k)%s = ''
        else
            call join_broken_link(lines, k)
            level = verify(lines(k)%s//' ', '#') - 1
            if (level >= 1 .and. level <= 6 .and. len(lines(k)%s) > level) then
                if (lines(k)%s(level + 1:level + 1) == ' ') then
                    call portable_heading(t, lines(k)%s(level + 2:), options, b)
                    id = lines(k)%s(:level + 1)
                    call take(b, heading)
                    lines(k)%s = id//heading
                    cycle
                end if
            end if
            call portable_line(lines(k)%s, options, b)
            call take(b, lines(k)%s)
        end if
    end do
    call admonition_quotes(lines)
    markdown = join(lines, NL)
end subroutine markdown_to_markdown

!> Write the text of a heading, after an anchor with the id it has in the HTML, as links are written for
!> those and Markdown renderers make their own differently: one given as `{#id}`, or else with the `toc`
!> extension the one that makes.
subroutine portable_heading(t, text, options, out)
    type(tree_t), intent(inout) :: t                !! the conversion, for the ids in use
    character(len=*), intent(in) :: text            !! the text of the heading
    type(markdown_options_t), intent(in) :: options !! what rendering depends on
    type(buffer_t), intent(inout) :: out            !! the result
    character(len=:), allocatable :: id, inner
    integer :: open, stop_at

    stop_at = len_trim(text)
    open = index(text(:stop_at), '{', back=.true.)
    id = ''
    if (open > 0 .and. text(stop_at:stop_at) == '}') then
        inner = strip(text(open + 1:stop_at - 1))
        if (starts_with(inner, ':')) inner = strip(inner(2:))
        if (starts_with(inner, '#') .and. index(inner, ' ') == 0) then
            id = inner(2:)
            stop_at = len_trim(text(:open - 1))
        end if
    end if
    if (len(id) == 0 .and. options%toc) call unique_id(t, text, id)
    if (len(id) > 0) call add(out, '<a id="'//id//'"></a>')
    call portable_line(text(:stop_at), options, out)
end subroutine portable_heading

!> Bring up the rest of a link whose target goes on to the next line, which only Python-Markdown allows.
subroutine join_broken_link(lines, k)
    type(string_t), intent(inout) :: lines(:)   !! the lines
    integer, intent(in) :: k                    !! the line
    integer :: at, close

    if (k == size(lines)) return
    at = index(lines(k)%s, '](', back=.true.)
    if (at == 0) return
    if (index(lines(k)%s(at:), ')') > 0) return
    close = index(lines(k + 1)%s, ')')
    if (close == 0) return
    lines(k)%s = lines(k)%s//strip(lines(k + 1)%s(:close))
    lines(k + 1)%s = strip(lines(k + 1)%s(close + 1:))
end subroutine join_broken_link

!> Write `line`, outside code blocks, in the form [[markdown_to_markdown]] gives it.
subroutine portable_line(line, options, out)
    character(len=*), intent(in) :: line            !! the line
    type(markdown_options_t), intent(in) :: options !! what rendering depends on
    type(buffer_t), intent(inout) :: out            !! the result
    character(len=:), allocatable :: name, url, label
    integer :: i, n, close, used
    logical :: found

    n = len(line)
    i = 1
    do while (i <= n)
        select case (line(i:i))
        case ('`')
            used = verify(line(i:)//' ', '`') - 1
            close = index(line(i + used:), repeat('`', used))
            if (close > 0) used = 2*used + close - 1
            call add(out, line(i:i + used - 1))
            i = i + used
            cycle
        case ('\')
            call portable_backslash(line, i, out, used)
            i = i + used
            cycle
        case ('[')
            if (i < n) then
                if (line(i + 1:i + 1) == '[') then
                    call find_ford_link(line, i, options, name, url, label, found, used)
                    if (used > 0) then
                        if (found) then
                            call add(out, '[`'//label//'`]('//url//')')
                        else
                            call add(out, '`'//name//'`')
                        end if
                        i = i + used
                        cycle
                    end if
                end if
            end if
        case (']')
            if (i < n) then
                if (line(i + 1:i + 1) == '(') then
                    close = index(line(i + 2:), ')')
                    if (close > 0) then
                        call add(out, '](')
                        call portable_target(line(i + 2:i + close), out)
                        call add(out, ')')
                        i = i + close + 2
                        cycle
                    end if
                end if
            end if
        end select
        call add(out, line(i:i))
        i = i + 1
    end do
end subroutine portable_line

!> Write what a backslash starts: math with dollar signs, or the backslash and the character after it.
subroutine portable_backslash(line, i, out, used)
    character(len=*), intent(in) :: line    !! the line
    integer, intent(in) :: i                !! where the backslash is
    type(buffer_t), intent(inout) :: out    !! the result
    integer, intent(out) :: used            !! how much was used
    integer :: close

    used = 1
    if (i < len(line)) then
        used = 2
        associate (c => line(i + 1:i + 1))
            if (c == '(' .or. c == '[') then
                close = index(line(i + 2:), '\'//merge(')', ']', c == '('))
                if (close > 0) then
                    call add(out, trim(merge('$ ', '$$', c == '('))//line(i + 2:i + close)//trim(merge('$ ', '$$', c == '(')))
                    used = close + 3
                    return
                end if
            end if
            ! display math over several lines, with its delimiters alone on their lines
            if ((c == '[' .or. c == ']') .and. len(strip(line)) == 2) then
                call add(out, '$$')
                return
            end if
        end associate
    end if
    call add(out, line(i:i + used - 1))
end subroutine portable_backslash

!> Write `target`, what is in the parentheses of a link, with a link to another page changed to its
!> Markdown file. Links elsewhere are left alone.
subroutine portable_target(target, out)
    character(len=*), intent(in) :: target  !! the link and any title
    type(buffer_t), intent(inout) :: out    !! the result
    integer :: stop_at, at

    stop_at = index(target, ' ') - 1
    if (stop_at < 0) stop_at = len(target)
    at = index(target(:stop_at), '#') - 1
    if (at >= 0) stop_at = at
    if (index(target(:stop_at), ':') > 0 .or. starts_with(target, '/') .or. .not. ends_with(target(:stop_at), '.html')) then
        call add(out, target)
    else
        call add(out, target(:stop_at - 5)//'.md'//target(stop_at + 1:))
    end if
end subroutine portable_target

!> Turn the admonitions that [[admonition_lines]] leaves into quotes.
subroutine admonition_quotes(lines)
    type(string_t), allocatable, intent(inout) :: lines(:)  !! the lines
    type(string_t), allocatable :: out(:)
    integer :: k

    if (.not. any([(starts_with(lines(k)%s, '@note '), k=1, size(lines))])) return
    allocate (out(0))
    k = 1
    do while (k <= size(lines))
        if (.not. starts_with(lines(k)%s, '@note ')) then
            call push(out, lines(k)%s)
            k = k + 1
            cycle
        end if
        call push(out, '> **'//lines(k)%s(7:)//'**')
        call push(out, '>')
        k = k + 1
        do while (k <= size(lines))
            if (starts_with(lines(k)%s, '    ')) then
                call push(out, '> '//lines(k)%s(5:))
            else if (len(lines(k)%s) > 0 .or. k == size(lines)) then
                exit
            else if (.not. starts_with(lines(k + 1)%s, '    ')) then
                exit
            else
                call push(out, '>')
            end if
            k = k + 1
        end do
    end do
    call move_alloc(out, lines)
end subroutine admonition_quotes

!> Expand tabs and blank lines of only spaces.
subroutine normalize_lines(lines)
    type(string_t), intent(inout) :: lines(:)   !! the lines
    integer :: k, j, column
    type(buffer_t) :: b

    do k = 1, size(lines)
        if (index(lines(k)%s, achar(9)) > 0) then
            column = 0
            do j = 1, len(lines(k)%s)
                if (lines(k)%s(j:j) == achar(9)) then
                    call add(b, repeat(' ', 4 - mod(column, 4)))
                    column = column + 4 - mod(column, 4)
                else
                    call add(b, lines(k)%s(j:j))
                    column = column + 1
                end if
            end do
            call take(b, lines(k)%s)
        end if
        if (verify(lines(k)%s, ' ') == 0) lines(k)%s = ''
    end do
end subroutine normalize_lines

!> Replace file include directives by the contents of the file.
recursive subroutine expand_file_includes(lines, options, depth)
    type(string_t), allocatable, intent(inout) :: lines(:)  !! the lines
    type(markdown_options_t), intent(in) :: options         !! what rendering depends on
    integer, intent(in) :: depth                            !! how many includes deep this is
    type(string_t), allocatable :: out(:), included(:)
    character(len=:), allocatable :: contents, msg, path, before, after
    integer :: k, a, b, stat, j

    if (depth > 16) return
    if (.not. allocated(options%base_path)) return
    if (.not. any([(index(lines(k)%s, '{!') > 0, k=1, size(lines))])) return
    allocate (out(0))
    do k = 1, size(lines)
        a = index(lines(k)%s, '{!')
        b = 0
        if (a > 0) b = index(lines(k)%s(a + 2:), '!}')
        if (a == 0 .or. b == 0) then
            call push(out, lines(k)%s)
            cycle
        end if
        ! not `join_path`, which returns a deferred-length string
        path = strip(lines(k)%s(a + 2:a + b))
        if (.not. starts_with(path, '/')) path = options%base_path//'/'//path
        call read_whole_file(path, contents, stat, msg)
        if (stat /= 0) then
            call warn('could not include '//path)
            call push(out, lines(k)%s)
            cycle
        end if
        included = split_lines(contents)
        call normalize_lines(included)
        call expand_file_includes(included, options, depth + 1)
        before = lines(k)%s(:a - 1)
        after = lines(k)%s(a + b + 3:)
        if (size(included) == 0) then
            call push(out, before//after)
            cycle
        end if
        included(1)%s = before//included(1)%s
        included(size(included))%s = included(size(included))%s//after
        do j = 1, size(included)
            call push(out, included(j)%s)
        end do
    end do
    call move_alloc(out, lines)
end subroutine expand_file_includes

!> The admonition type that starts at `line`, or `''`, with where it is and what follows it.
subroutine admonition_start(line, prefix, kind, rest)
    character(len=*), intent(in) :: line                !! the line
    character(len=*), intent(in) :: prefix              !! `@` or `@end`
    character(len=:), allocatable, intent(out) :: kind  !! the type, in lowercase, or `''`
    character(len=:), allocatable, intent(out) :: rest  !! what follows it
    character(len=*), parameter :: KINDS(*) = [character(len=7) :: 'note', 'warning', 'todo', 'bug', 'history']
    integer :: k, at, n

    kind = ''
    rest = ''
    at = verify(line, ' ')
    if (at == 0) return
    do k = 1, size(KINDS)
        n = len_trim(KINDS(k))
        if (at + len(prefix) + n - 1 > len(line)) cycle
        if (lowercase(line(at:at + len(prefix) + n - 1)) == prefix//KINDS(k) (1:n)) then
            kind = KINDS(k) (1:n)
            rest = strip(line(at + len(prefix) + n:))
            return
        end if
    end do
end subroutine admonition_start

!> Turn `@note` blocks into a line `@note Type` followed by indented lines, ending at `@endnote`, a
!> blank line, another admonition, or the end of the text.
subroutine admonition_lines(lines)
    type(string_t), allocatable, intent(inout) :: lines(:)  !! the lines
    type(string_t), allocatable :: out(:)
    character(len=:), allocatable :: kind, rest, end_kind, end_rest
    integer :: k, j, stop_at, blank
    logical :: explicit

    if (.not. any([(index(lines(k)%s, '@') > 0, k=1, size(lines))])) return
    allocate (out(0))
    k = 1
    do while (k <= size(lines))
        call admonition_start(lines(k)%s, '@', kind, rest)
        if (len(kind) == 0) then
            call push(out, lines(k)%s)
            k = k + 1
            cycle
        end if
        ! the end: an end marker if there is one before the next admonition, or the first blank line
        stop_at = size(lines)
        blank = 0
        explicit = .false.
        do j = k + 1, size(lines)
            call admonition_start(lines(j)%s, '@end', end_kind, end_rest)
            if (len(end_kind) > 0) then
                stop_at = j
                explicit = .true.
                exit
            end if
            call admonition_start(lines(j)%s, '@', end_kind, end_rest)
            if (len(end_kind) > 0) then
                stop_at = j - 1
                exit
            end if
            if (len(lines(j)%s) == 0 .and. blank == 0) blank = j
        end do
        if (.not. explicit .and. blank > 0) stop_at = blank - 1

        call push(out, '')
        call push(out, '@note '//achar(iachar(kind(1:1)) - 32)//kind(2:))
        if (len(rest) > 0) call push(out, '    '//rest)
        do j = k + 1, stop_at
            if (explicit .and. j == stop_at) exit
            if (len(lines(j)%s) == 0) then
                call push(out, '')
            else
                call push(out, '    '//lines(j)%s)
            end if
        end do
        call push(out, '')
        if (explicit) then
            call admonition_start(lines(stop_at)%s, '@end', end_kind, end_rest)
            if (len(end_rest) > 0) call push(out, end_rest)
        end if
        k = stop_at + 1
    end do
    call move_alloc(out, lines)
end subroutine admonition_lines

!> Replace `|alias|` by its value. `\|alias|` gives the text without the backslash.
subroutine substitute_aliases(lines, aliases)
    type(string_t), intent(inout) :: lines(:)       !! the lines
    type(map_entry_t), intent(in) :: aliases(:)     !! the aliases
    type(buffer_t) :: b
    integer :: k, i, j, a
    logical :: found, changed

    do k = 1, size(lines)
        if (index(lines(k)%s, '|') == 0) cycle
        associate (line => lines(k)%s)
            changed = .false.
            i = 1
            do while (i <= len(line))
                if (line(i:i) /= '|') then
                    call add(b, line(i:i))
                    i = i + 1
                    cycle
                end if
                j = 0
                if (i < len(line)) then
                    if (line(i + 1:i + 1) /= ' ') j = index(line(i + 1:), '|')
                end if
                found = .false.
                if (j > 0 .and. (i == 1 .or. line(max(1, i - 1):max(1, i - 1)) /= '\')) then
                    do a = 1, size(aliases)
                        if (aliases(a)%key == line(i + 1:i + j - 1)) then
                            call add(b, aliases(a)%value)
                            i = i + j + 1
                            found = .true.
                            changed = .true.
                            exit
                        end if
                    end do
                end if
                if (found) cycle
                if (i > 1 .and. j > 0) then
                    if (line(i - 1:i - 1) == '\' .and. b%n > 0) then
                        b%n = b%n - 1
                        changed = .true.
                    end if
                end if
                call add(b, '|')
                i = i + 1
            end do
        end associate
        if (changed) then
            call take(b, lines(k)%s)
        else
            b%n = 0
        end if
    end do
end subroutine substitute_aliases

!> The length of the code fence that `line` starts with, or 0.
pure integer function fence_length(line)
    character(len=*), intent(in) :: line    !! the line
    character :: c

    fence_length = 0
    if (len(line) < 3) return
    c = line(1:1)
    if (c /= '`' .and. c /= '~') return
    fence_length = verify(line//' ', c) - 1
    if (fence_length < 3) fence_length = 0
end function fence_length

!> An id for a heading with text `html`, not used before. Like Python-Markdown's `slugify`, this drops
!> punctuation and turns each run of blanks and hyphens into one hyphen.
subroutine unique_id(t, html, id)
    type(tree_t), intent(inout) :: t                !! the conversion
    character(len=*), intent(in) :: html            !! the heading
    character(len=:), allocatable, intent(out) :: id !! the id
    type(buffer_t) :: b
    character(len=:), allocatable :: base
    character(len=12) :: number
    logical :: in_tag, separated, hyphen
    integer :: k, n, semicolon

    in_tag = .false.
    separated = .false.
    hyphen = .false.
    k = 0
    do while (k < len(html))
        k = k + 1
        associate (c => html(k:k))
            if (c == '<') in_tag = .true.
            if (in_tag) then
                if (c == '>') in_tag = .false.
                cycle
            end if
            if (c == '&') then
                semicolon = index(html(k:min(k + 9, len(html))), ';')
                if (semicolon > 0) k = k + semicolon - 1
            else if (c == '-' .or. c == ' ' .or. c == achar(9) .or. c == achar(10)) then
                separated = .true.
                hyphen = hyphen .or. c == '-'
            else if (index(WORD_CHARS, c) > 0) then
                if (separated .and. (b%n > 0 .or. hyphen)) call add(b, '-')
                separated = .false.
                hyphen = .false.
                call add(b, lower_char(c))
            end if
        end associate
    end do
    if (hyphen) call add(b, '-')
    call take(b, base)
    id = base
    n = 0
    do while (contains_string(t%ids, id) .or. len(id) == 0)
        n = n + 1
        number = int_text(n)
        id = base//'_'//trim(number)
    end do
    call push(t%ids, id)
end subroutine unique_id

!> Write math for MathJax.
subroutine math(tex, display, out)
    character(len=*), intent(in) :: tex     !! the TeX
    logical, intent(in) :: display          !! true for display math
    type(buffer_t), intent(inout) :: out    !! the HTML

    if (display) then
        call add(out, NL//'<script type="math/tex; mode=display">')
    else
        call add(out, '<script type="math/tex">')
    end if
    call add(out, tex)
    call add(out, '</script>')
    if (display) call add(out, NL)
end subroutine math

!> Find what the `[[name(type):child(type)]]` at `i` refers to. `used` is 0 if it is not such a link, and
!> `found` false, after a warning, if it refers to nothing.
subroutine find_ford_link(text, i, options, name, url, label, found, used)
    character(len=*), intent(in) :: text                !! the text
    integer, intent(in) :: i                            !! where it is
    type(markdown_options_t), intent(in) :: options     !! what rendering depends on
    character(len=:), allocatable, intent(out) :: name  !! the name in the link
    character(len=:), allocatable, intent(out) :: url   !! where it goes
    character(len=:), allocatable, intent(out) :: label !! the text to show
    logical, intent(out) :: found                       !! false if nothing has that name
    integer, intent(out) :: used                        !! how much was used
    character(len=:), allocatable :: inner, entity, child, child_entity
    integer :: close, colon

    used = 0
    found = .false.
    if (.not. associated(options%resolver)) return
    close = index(text(i:), ']]')
    if (close < 4) return
    inner = remove_blanks(text(i + 2:i + close - 2))
    if (verify(inner, WORD_CHARS//'.():') /= 0) return
    colon = index(inner, ':')
    child = ''
    child_entity = ''
    if (colon > 0) then
        call name_and_entity(inner(colon + 1:), child, child_entity)
        inner = inner(:colon - 1)
    end if
    call name_and_entity(inner, name, entity)
    call options%resolver(options%resolver_data, name, entity, child, child_entity, url, label, found)
    used = close + 1
    if (.not. found) call warn('Could not substitute link '//text(i:i + close)//", '"//name//"' not found")
end subroutine find_ford_link

!> Split `name(entity)`.
subroutine name_and_entity(text, name, entity)
    character(len=*), intent(in) :: text                    !! the text
    character(len=:), allocatable, intent(out) :: name      !! the name
    character(len=:), allocatable, intent(out) :: entity    !! the entity type, or `''`
    integer :: open

    open = index(text, '(')
    if (open > 0) then
        name = text(:open - 1)
        entity = text(open + 1:len(text) - 1)
    else
        name = text
        entity = ''
    end if
end subroutine name_and_entity

end module fdoc_markdown
