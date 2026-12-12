module fdoc_project_file
!! Reading settings from a project file, such as `ford.md`.
!!
!! A project file starts with Markdown metadata, optionally between `---` lines: `key: value` lines,
!! with values continued on lines indented by four or more blanks. Metadata ends at the first blank
!! line, at an end marker, or at a line that fits neither form. The rest of the file is the text of
!! the front page. Settings are not read from `fpm.toml` or any other TOML.
use ffmt_fs, only: join_path
use fdoc_util
use fdoc_settings, only: settings_t, new_settings, set_option, is_option
use fdoc_progress, only: warn
implicit none
private

public :: parse_metadata, load_project, metadata_t

type :: meta_item_t
    !! A metadata key and the values given for it.
    character(len=:), allocatable :: key
    type(string_t), allocatable :: values(:)
end type meta_item_t

type :: metadata_t
    !! The metadata of a project file and what follows it.
    type(meta_item_t), allocatable :: items(:)
    type(string_t), allocatable :: body(:)      !! the lines after the metadata
end type metadata_t

contains

!> Split project file `text` into metadata and body.
subroutine parse_metadata(text, meta)
    character(len=*), intent(in) :: text    !! the file
    type(metadata_t), intent(out) :: meta   !! the result
    type(string_t), allocatable :: lines(:)
    character(len=:), allocatable :: key, value
    integer :: n, current

    lines = split_lines(text)
    allocate (meta%items(0))
    n = 1
    if (size(lines) > 0) then
        if (is_marker(lines(1)%s, '-')) n = 2
    end if
    current = 0
    do while (n <= size(lines))
        associate (line => lines(n)%s)
            if (strip(line) == '' .or. is_marker(line, '-') .or. is_marker(line, '.')) then
                n = n + 1
                exit
            end if
            if (match_key(line, key, value)) then
                call add_value(meta, key, value, current)
            else if (current > 0 .and. leading_blanks(line) >= 4) then
                call push(meta%items(current)%values, strip(line))
            else
                exit
            end if
        end associate
        n = n + 1
    end do
    meta%body = lines(n:)
end subroutine parse_metadata

!> Add a value for `key`, whose position in `meta%items` is returned in `current`.
subroutine add_value(meta, key, value, current)
    type(metadata_t), intent(inout) :: meta !! the metadata
    character(len=*), intent(in) :: key     !! the key
    character(len=*), intent(in) :: value   !! the value
    integer, intent(out) :: current         !! the item for `key`
    type(meta_item_t), allocatable :: items(:)
    integer :: k

    do k = 1, size(meta%items)
        if (meta%items(k)%key == key) then
            current = k
            call push(meta%items(k)%values, value)
            return
        end if
    end do
    allocate (items(size(meta%items) + 1))
    do k = 1, size(meta%items)
        call move_alloc(meta%items(k)%key, items(k)%key)
        call move_alloc(meta%items(k)%values, items(k)%values)
    end do
    current = size(items)
    items(current)%key = key
    call push(items(current)%values, value)
    call move_alloc(items, meta%items)
end subroutine add_value

!> Number of blanks at the start of `line`.
pure integer function leading_blanks(line)
    character(len=*), intent(in) :: line    !! the line
    leading_blanks = verify(line, ' ') - 1
    if (leading_blanks < 0) leading_blanks = len(line)
end function leading_blanks

!> True if `line` is three of `c`, alone or followed by whitespace and anything else.
pure logical function is_marker(line, c)
    character(len=*), intent(in) :: line    !! the line
    character, intent(in) :: c              !! the marker character
    is_marker = len(line) >= 3
    if (.not. is_marker) return
    is_marker = line(1:3) == c//c//c
    if (is_marker .and. len(line) > 3) is_marker = line(4:4) == ' ' .or. line(4:4) == achar(9)
end function is_marker

!> True if `line` is `key: value`, indented by at most three blanks.
logical function match_key(line, key, value)
    character(len=*), intent(in) :: line                !! the line
    character(len=:), allocatable, intent(out) :: key   !! the key, in lowercase
    character(len=:), allocatable, intent(out) :: value !! the value
    character(len=*), parameter :: KEY_CHARS = &
                                   'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-'
    integer :: a, b

    match_key = .false.
    a = leading_blanks(line) + 1
    if (a > 4 .or. a > len(line)) return
    b = verify(line(a:), KEY_CHARS)
    if (b <= 1) return
    b = a + b - 1
    if (line(b:b) /= ':') return
    key = lowercase(line(a:b - 1))
    value = strip(line(b + 1:))
    match_key = .true.
end function match_key

!> Read the settings and front page text of the project, from the metadata and the text of the project
!> file. With no `path` the project file is `ford.md` in `directory`.
subroutine load_project(path, directory, s, body, stat, errmsg)
    character(len=*), intent(in) :: path                !! the project file, or `''`
    character(len=*), intent(in) :: directory           !! its directory
    type(settings_t), intent(out) :: s                  !! the settings
    character(len=:), allocatable, intent(out) :: body  !! the front page text
    integer, intent(out) :: stat                        !! nonzero on failure
    character(len=:), allocatable, intent(out) :: errmsg  !! what is wrong
    type(metadata_t) :: meta
    character(len=:), allocatable :: text, file
    logical :: exists
    integer :: k

    s = new_settings()
    stat = 0
    file = path
    if (len(file) == 0) then
        inquire (file=join_path(directory, 'ford.md'), exist=exists)
        if (exists) file = join_path(directory, 'ford.md')
    end if
    if (len(file) == 0) then
        stat = 1
        errmsg = 'no project file: give one, or put a ford.md in '//directory
        return
    end if
    if (ends_with(file, '.toml')) then
        stat = 1
        errmsg = file//': settings are not read from TOML; give a project file such as ford.md'
        return
    end if
    call read_whole_file(file, text, stat, errmsg)
    if (stat /= 0) return
    call parse_metadata(text, meta)
    body = join(meta%body, achar(10))
    do k = 1, size(meta%items)
        associate (item => meta%items(k))
            if (.not. is_option(item%key)) then
                call warn("In '"//file//"': Ignoring unknown Ford metadata key '"//item%key//"'")
                cycle
            end if
            call set_option(s, item%key, item%values, stat, errmsg)
            if (stat /= 0) then
                errmsg = "Error parsing settings from '"//file//"': "//errmsg
                return
            end if
        end associate
    end do
end subroutine load_project

end module fdoc_project_file
