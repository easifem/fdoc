module fdoc_site
!! What the pages of the Markdown output share: the page of each entity, the members of each list, where
!! each type is used, and where the source of each entity is.
use fdoc_util
use fdoc_buffer
use fdoc_model
use fdoc_settings, only: settings_t
use fdoc_project, only: project_t
use fdoc_pages, only: page_t
use fdoc_urls, only: entity_url, page_name, is_shown, page_entity, TOP_DIRECTORIES
use fdoc_progress, only: warn
use fdoc_shell, only: make_directory, remove_directory, copy_file, copy_path
use ffmt_fs, only: is_directory
implicit none
private

public :: assign_pages
public :: site_t, prepare_site, copy_project_files, page_directories, children_of, has_page, display_name, entity_word
public :: wants_source, logo_name, repeats_module, sort_ids

!> How a procedure uses a type, as bits of `type_uses_t%roles`: it takes it with `intent(in)`,
!> `intent(inout)`, `intent(out)` or no intent, or returns it.
integer, parameter, public :: ROLE_IN = 1, ROLE_INOUT = 2, ROLE_OUT = 4, ROLE_RESULT = 8, ROLE_OTHER = 16

integer, parameter, public :: LIST_FILES = 1, LIST_MODULES = 2, LIST_PROCEDURES = 3, LIST_ABSINT = 4, LIST_TYPES = 5
integer, parameter, public :: LIST_PROGRAMS = 6, LIST_BLOCKDATA = 7, LIST_NAMELISTS = 8
integer, parameter, public :: NUM_LISTS = 8

character(len=*), parameter, public :: LIST_FILE(NUM_LISTS) = [character(len=10) :: 'files', 'modules', 'procedures', 'absint', &
                                                       'types', 'programs', 'blockdata', 'namelists']
character(len=*), parameter, public :: LIST_TITLE(NUM_LISTS) = [character(len=19) :: 'Source Files', 'Modules', 'Procedures', &
                                                        'Abstract Interfaces', 'Derived Types', 'Programs', 'Block Data', &
                                                        'Namelists']

character(len=*), parameter, public :: LIST_NOUN(NUM_LISTS) = [character(len=18) :: 'File', 'Module', 'Procedure', &
                                                       'Abstract Interface', 'Type', 'Program', 'Block Data Unit', &
                                                       'Namelist']

type :: index_list_t
    !! Entities, by index.
    integer, allocatable :: ids(:)              !! the entities
end type index_list_t

type :: site_t
    !! What every page needs.
    type(project_t), pointer :: p => null()     !! the project
    type(settings_t), pointer :: s => null()    !! the settings
    type(index_list_t), allocatable :: members(:)   !! the entities of each list page
    type(page_t), pointer :: pages(:) => null() !! the static pages
    integer, allocatable :: use_slot(:)         !! for each entity, its place in `type_uses`, or 0
    type(type_uses_t), allocatable :: type_uses(:)  !! where each type is used
end type site_t

type :: type_uses_t
    !! Where a type is used.
    integer, allocatable :: procedures(:)   !! the procedures that take it or return it
    integer, allocatable :: roles(:)        !! for each of them, how, as `ROLE_*` bits
    integer, allocatable :: components(:)   !! the types that hold it
    integer, allocatable :: variables(:)    !! the module variables of this type
end type type_uses_t

contains

!> Give each entity with a page of its own a page name that is unique in its directory, as FORD does:
!> `name`, then `name~2`.
!>
!> Modules and submodules come first, as their page names are the directories of what they hold. Two
!> submodules can share a name, and a module can be named like one of the [[TOP_DIRECTORIES]].
subroutine assign_pages(p)
    type(project_t), intent(inout) :: p     !! the project
    character(len=:), allocatable :: url, name
    type(name_index_t) :: seen, directories
    integer :: k, count, at, pass
    logical :: unit

    do k = 1, size(TOP_DIRECTORIES)
        call index_set(directories, trim(TOP_DIRECTORIES(k)), 1)
    end do
    do pass = 1, 2
        do k = 1, p%list%n
            associate (e => p%list%box(k)%e)
                if (e%kind == E_NONE .or. .not. allocated(e%name)) cycle
                if (allocated(e%external_url)) cycle
                ! these are parts of the page of what holds them
                select case (e%kind)
                case (E_VARIABLE, E_BOUNDPROC, E_COMMON, E_ENUM, E_FINAL)
                    cycle
                end select
                unit = e%kind == E_MODULE .or. e%kind == E_SUBMODULE
                if (unit .neqv. pass == 1) cycle
                if (unit) then
                    call page_name(e%name, name)
                    count = index_find(directories, name) + 1
                    call index_set(directories, name, count)
                    if (count > 1) e%page = name//'~'//trim(int_text(count))
                    cycle
                end if
                if (e%kind == E_FILE) then
                    at = last_separator(e%name)
                    call page_name(e%name(at + 1:), name)
                    e%page = name
                end if
                call entity_url(p%list, k, url)
                if (len(url) == 0 .or. index(url, '#') > 0) cycle
                count = index_find(seen, url) + 1
                call index_set(seen, url, count)
                if (count > 1) then
                    call page_name(e%name, name)
                    if (e%kind == E_FILE) name = e%page
                    e%page = name//'~'//trim(int_text(count))
                end if
            end associate
        end do
    end do
end subroutine assign_pages

!> Length of the result of [[display_name]].
pure integer function display_length(e)
    type(entity_t), intent(in) :: e     !! the entity

    display_length = len(e%name)
    if (e%kind == E_FILE) display_length = len(e%name) - last_separator(e%name)
end function display_length

!> The members of each list page, in the order of the `sort` setting.
subroutine collect_lists(site)
    type(site_t), intent(inout) :: site     !! the site
    integer :: k, which

    allocate (site%members(NUM_LISTS))
    do which = 1, NUM_LISTS
        allocate (site%members(which)%ids(0))
    end do
    do k = 1, site%p%list%n
        which = list_of(site, k)
        if (which > 0) call push_int(site%members(which)%ids, k)
    end do
    do which = 1, NUM_LISTS
        call sort_ids(site, site%members(which)%ids)
    end do
end subroutine collect_lists

!> The list page that entity `id` belongs on, or 0.
integer function list_of(site, id) result(which)
    type(site_t), intent(in) :: site    !! the site
    integer, intent(in) :: id           !! the entity
    logical :: page

    which = 0
    associate (e => site%p%list%box(id)%e)
        if (allocated(e%external_url) .or. .not. e%visible .or. .not. allocated(e%name)) return
        page = has_page(site, id)
        select case (e%kind)
        case (E_FILE); which = LIST_FILES
        case (E_MODULE, E_SUBMODULE); which = LIST_MODULES
        case (E_PROGRAM); which = LIST_PROGRAMS
        case (E_BLOCKDATA); which = LIST_BLOCKDATA
        case (E_NAMELIST); which = LIST_NAMELISTS
        case (E_TYPE); if (page) which = LIST_TYPES
        case (E_INTERFACE); if (page) which = LIST_PROCEDURES
        case (E_SUBROUTINE, E_FUNCTION, E_MODPROC)
            if (.not. page) return
            which = merge(LIST_ABSINT, LIST_PROCEDURES, e%iface == IFACE_ABSTRACT)
        end select
    end associate
end function list_of

!> True if entity `id` has a page of its own.
logical function has_page(site, id)
    type(site_t), intent(in) :: site    !! the site
    integer, intent(in) :: id           !! the entity
    character(len=:), allocatable :: url

    associate (e => site%p%list%box(id)%e)
        has_page = .false.
        if (e%kind == E_NONE .or. e%kind == E_VARIABLE .or. e%kind == E_BOUNDPROC .or. e%kind == E_FINAL .or. &
            e%kind == E_COMMON .or. e%kind == E_ENUM) return
        if (.not. allocated(e%name) .or. allocated(e%external_url) .or. .not. e%visible) return
    end associate
    call entity_url(site%p%list, id, url)
    has_page = len(url) > 0 .and. index(url, '#') == 0
end function has_page

!> True if `a` sorts before `b`, for the `sort` setting.
logical function sorts_before(site, a, b)
    type(site_t), intent(in) :: site    !! the site
    integer, intent(in) :: a            !! one entity
    integer, intent(in) :: b            !! the other
    character(len=:), allocatable :: mode
    integer :: pa, pb

    mode = site%s%sort
    sorts_before = .false.
    if (mode == 'src') return
    associate (x => site%p%list%box(a)%e, y => site%p%list%box(b)%e)
        if (starts_with(mode, 'permission')) then
            pa = permission_rank(x)
            pb = permission_rank(y)
            if (pa /= pb) then
                sorts_before = pa < pb
                return
            end if
            if (mode == 'permission') return
        end if
        if (starts_with(mode, 'type')) then
            if (allocated(x%vartype) .and. allocated(y%vartype)) then
                if (x%vartype /= y%vartype) then
                    sorts_before = llt(x%vartype, y%vartype)
                    return
                end if
            end if
            if (mode == 'type') return
        end if
        sorts_before = llt(lowercase(x%name), lowercase(y%name))
    end associate
end function sorts_before

!> The order of the permission of `e`.
pure integer function permission_rank(e)
    type(entity_t), intent(in) :: e     !! the entity

    permission_rank = 0
    if (.not. allocated(e%permission)) return
    select case (e%permission)
    case ('public'); permission_rank = 1
    case ('protected'); permission_rank = 2
    case ('private'); permission_rank = 3
    end select
end function permission_rank

!> Sort `ids`, keeping the source order of equal entries.
subroutine sort_ids(site, ids)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(inout) :: ids(:)        !! the entities
    integer :: i, j, id

    if (site%s%sort == 'src') return
    do i = 2, size(ids)
        id = ids(i)
        j = i - 1
        do while (j >= 1)
            if (.not. sorts_before(site, id, ids(j))) exit
            ids(j + 1) = ids(j)
            j = j - 1
        end do
        ids(j + 1) = id
    end do
end subroutine sort_ids

!> The visible children of `id` that `want` accepts, sorted: 1 variables, 2 functions, 3 subroutines,
!> 4 explicit and generic interfaces, 5 abstract interfaces, 6 types, 7 bindings, 8 final procedures,
!> 9 namelists, 10 common blocks, 11 enumerations, 12 separate module procedures.
subroutine children_of(site, id, want, ids)
    type(site_t), intent(in) :: site            !! the site
    integer, intent(in) :: id                   !! the entity
    integer, intent(in) :: want                 !! what to find
    integer, allocatable, intent(out) :: ids(:) !! the children
    integer :: k, child

    allocate (ids(0))
    associate (e => site%p%list%box(id)%e)
        do k = 1, size(e%children)
            child = e%children(k)
            if (accepts(site%p%list%box(child)%e, want)) call push_int(ids, child)
        end do
        if (allocated(e%more%inherited)) then
            do k = 1, size(e%more%inherited)
                child = e%more%inherited(k)
                if (accepts(site%p%list%box(child)%e, want) .and. contains_string(e%display, &
                                                                                  site%p%list%box(child)%e%permission)) then
                    call push_int(ids, child)
                end if
            end do
        end if
    end associate
    call sort_ids(site, ids)
end subroutine children_of

!> True if `c` is of the category `want` of [[children_of]].
pure logical function accepts(c, want)
    type(entity_t), intent(in) :: c     !! the entity
    integer, intent(in) :: want         !! the category
    logical :: separate

    accepts = .false.
    if (.not. c%visible .or. c%kind == E_NONE) return
    ! the interface of a separate module procedure, whose body has been found, is shown as a procedure
    separate = c%iface == IFACE_EXPLICIT .and. c%implements > 0
    select case (want)
    case (1); accepts = c%kind == E_VARIABLE .and. c%var_role == VAR_PLAIN
    case (2); accepts = c%kind == E_FUNCTION .and. (c%iface == IFACE_NONE .or. separate)
    case (3); accepts = c%kind == E_SUBROUTINE .and. (c%iface == IFACE_NONE .or. separate)
    case (4); accepts = c%kind == E_INTERFACE .or. (c%iface == IFACE_EXPLICIT .and. .not. separate)
    case (5); accepts = c%iface == IFACE_ABSTRACT
    case (6); accepts = c%kind == E_TYPE
    case (7); accepts = c%kind == E_BOUNDPROC
    case (8); accepts = c%kind == E_FINAL
    case (9); accepts = c%kind == E_NAMELIST
    case (10); accepts = c%kind == E_COMMON
    case (11); accepts = c%kind == E_ENUM
    case (12); accepts = c%kind == E_MODPROC
    end select
end function accepts

!> The name in the site of the file of the `logo` setting: `logo`, with its extension, or `''` if there
!> is no such file.
subroutine logo_name(s, name)
    type(settings_t), intent(in) :: s                   !! the settings
    character(len=:), allocatable, intent(out) :: name  !! the name
    logical :: found
    integer :: at

    name = ''
    if (.not. allocated(s%logo)) return
    !$omp critical (file_io)
    inquire (file=s%logo, exist=found)
    !$omp end critical (file_io)
    if (.not. found) return
    at = max(index(s%logo, '.', back=.true.), last_separator(s%logo) + 1)
    name = 'logo'//s%logo(at:)
    if (index(name, '.') == 0) name = 'logo'
end subroutine logo_name

!> The base name of a file entity, or the name of another.
pure function display_name(e) result(name)
    type(entity_t), intent(in) :: e     !! the entity
    character(len=display_length(e)) :: name
    integer :: at

    at = 0
    if (e%kind == E_FILE) at = last_separator(e%name)
    name = e%name(at + 1:)
end function display_name


!> True if a statement before number `k` of `uses` names the same module.
logical function repeats_module(uses, k)
    type(use_t), intent(in) :: uses(:)      !! the `use` statements
    integer, intent(in) :: k                !! which one
    integer :: j

    repeats_module = .false.
    do j = 1, k - 1
        repeats_module = uses(j)%module == uses(k)%module
        if (repeats_module) return
    end do
end function repeats_module

!> True if the source of entity `id` should be shown.
logical function wants_source(site, id)
    type(site_t), intent(in) :: site    !! the site
    integer, intent(in) :: id           !! the entity
    logical :: flag, ok
    integer :: k

    wants_source = site%s%source
    associate (e => site%p%list%box(id)%e)
        do k = 1, size(e%meta)
            if (e%meta(k)%key /= 'source') cycle
            call parse_bool(e%meta(k)%values(1)%s, flag, ok)
            if (ok) wants_source = flag
        end do
    end associate
end function wants_source

!> Find the code of each procedure and type in the text of its file. Files are handled in parallel.
subroutine locate_sources(site)
    type(site_t), intent(inout) :: site     !! the site
    integer, allocatable :: ids(:), starts(:)
    integer :: k, n, runs, r, file

    allocate (ids(site%p%list%n), starts(site%p%list%n + 1))
    n = 0
    runs = 0
    file = 0
    do k = 1, site%p%list%n
        associate (e => site%p%list%box(k)%e)
            if (.not. is_procedure(e%kind) .and. e%kind /= E_TYPE .and. e%kind /= E_MODPROC) cycle
            if (allocated(e%external_url)) cycle
            ! a hidden body is shown on the page of its interface
            if (.not. e%visible .and. page_entity(site%p%list, k) == k) cycle
            if (.not. wants_source(site, k)) cycle
            n = n + 1
            ids(n) = k
            if (e%file /= file) then
                file = e%file
                runs = runs + 1
                starts(runs) = n
            end if
        end associate
    end do
    starts(runs + 1) = n + 1
    !$omp parallel do schedule(dynamic) num_threads(max(1, site%s%parallel)) default(shared) private(r)
    do r = 1, runs
        call locate_in_file(site, ids(starts(r):starts(r + 1) - 1))
    end do
    !$omp end parallel do
end subroutine locate_sources

!> Find the code of entities `ids`, all from one file. They are in source order, so each search starts
!> where the last one found something. Only the lines that name a construct are searched, as a name
!> that is not in the file, like those a preprocessor makes, would otherwise cost two readings of the file.
subroutine locate_in_file(site, ids)
    type(site_t), intent(inout) :: site     !! the site
    integer, intent(in) :: ids(:)           !! the entities
    character(len=:), allocatable :: low
    integer, allocatable :: starts(:), stops(:)
    integer :: k, cursor, found, first, last

    ! on the heap and lowered in place, as a whole file would not fit on the stack of a thread
    low = site%p%list%box(site%p%list%box(ids(1))%e%file)%e%source_text
    call lower_in_place(low)
    call construct_lines(low, starts, stops)
    cursor = 1
    do k = 1, size(ids)
        associate (e => site%p%list%box(ids(k))%e)
            select case (e%kind)
            case (E_SUBROUTINE)
                call find_source(low, starts, stops, cursor, 'subroutine', lowercase(e%name), found, first, last)
                if (first == 0 .and. cursor > 1) &
                    call find_source(low, starts, stops, 1, 'subroutine', lowercase(e%name), found, first, last)
            case (E_FUNCTION)
                call find_source(low, starts, stops, cursor, 'function', lowercase(e%name), found, first, last)
                if (first == 0 .and. cursor > 1) &
                    call find_source(low, starts, stops, 1, 'function', lowercase(e%name), found, first, last)
            case (E_MODPROC)
                call find_source(low, starts, stops, cursor, 'procedure', lowercase(e%name), found, first, last)
                if (first == 0 .and. cursor > 1) &
                    call find_source(low, starts, stops, 1, 'procedure', lowercase(e%name), found, first, last)
            case default
                call find_source(low, starts, stops, cursor, 'type', lowercase(e%name), found, first, last)
                if (first == 0 .and. cursor > 1) &
                    call find_source(low, starts, stops, 1, 'type', lowercase(e%name), found, first, last)
            end select
            if (first == 0) cycle
            e%source_first = first
            e%source_last = last
            cursor = found
        end associate
    end do
end subroutine locate_in_file

!> The lines of `low` that could start or end a procedure or type.
pure subroutine construct_lines(low, starts, stops)
    character(len=*), intent(in) :: low             !! the file, in lowercase
    integer, allocatable, intent(out) :: starts(:)  !! where each line starts
    integer, allocatable, intent(out) :: stops(:)   !! where each line ends
    integer :: pass, i, j, stop_at, n

    do pass = 1, 2
        n = 0
        i = 1
        do while (i <= len(low))
            j = index(low(i:), achar(10))
            stop_at = merge(len(low), i + j - 2, j == 0)
            if (index(low(i:stop_at), 'subroutine') > 0 .or. index(low(i:stop_at), 'function') > 0 .or. &
                index(low(i:stop_at), 'type') > 0 .or. index(low(i:stop_at), 'procedure') > 0) then
                n = n + 1
                if (pass == 2) then
                    starts(n) = i
                    stops(n) = stop_at
                end if
            end if
            if (j == 0) exit
            i = stop_at + 2
        end do
        if (pass == 1) allocate (starts(n), stops(n))
    end do
end subroutine construct_lines

!> Find the text of the construct `keyword name` in `low`, from its first line to its `end` line.
subroutine find_source(low, starts, stops, from, keyword, name, found, first, last)
    character(len=*), intent(in) :: low     !! the file, in lowercase
    integer, intent(in) :: starts(:)        !! where the lines to search start
    integer, intent(in) :: stops(:)         !! where they end
    integer, intent(in) :: from             !! the line to start from
    character(len=*), intent(in) :: keyword !! `subroutine`, `function`, `procedure` or `type`
    character(len=*), intent(in) :: name    !! the name, in lowercase
    integer, intent(out) :: found           !! the line where it starts
    integer, intent(out) :: first           !! where it starts, or 0
    integer, intent(out) :: last            !! where it ends
    integer :: k, at, comment

    first = 0
    last = 0
    found = 0
    do k = from, size(starts)
        associate (line => low(starts(k):stops(k)))
            if (index(line, name) == 0) cycle
            comment = index(line, '!')
            if (comment == 0) comment = len(line) + 1
            at = line_has(line(:comment - 1), keyword, name)
            ! a `module procedure` statement, not a binding
            if (keyword == 'procedure' .and. first == 0 .and. .not. starts_word(adjustl(line), 'module')) at = 0
            if (at > 0 .and. first == 0 .and. .not. starts_word(adjustl(line), 'end')) then
                first = starts(k)
                found = k
            else if (first > 0 .and. at > 0 .and. starts_word(adjustl(line), 'end')) then
                last = stops(k)
                return
            end if
        end associate
    end do
    first = 0
end subroutine find_source

!> The position of `keyword` followed by `name` in `line`, or 0.
pure integer function line_has(line, keyword, name)
    character(len=*), intent(in) :: line    !! the line
    character(len=*), intent(in) :: keyword !! the keyword
    character(len=*), intent(in) :: name    !! the name
    integer :: k, n

    line_has = 0
    do k = 1, len(line) - len(keyword) + 1
        if (.not. word_at(line, k, keyword)) cycle
        n = k + len(keyword)
        do while (n <= len(line))
            if (index(' :,', line(n:n)) == 0) exit
            if (line(n:n) == ',') exit
            n = n + 1
        end do
        if (n <= len(line)) then
            if (word_at(line, n, name)) then
                line_has = k
                return
            end if
        end if
    end do
    if (keyword == 'type' .and. index(line, '::') > 0) then
        n = index(line, '::') + 2
        n = n + verify(line(n:)//'x', ' ') - 1
        if (word_at(line, n, name) .and. starts_word(adjustl(line), 'type')) line_has = 1
    end if
end function line_has

!> What entity `e` is, as the title of its page says.
subroutine entity_word(e, word)
    type(entity_t), intent(in) :: e                     !! the entity
    character(len=:), allocatable, intent(out) :: word  !! what it is

    select case (e%kind)
    case (E_MODULE); word = 'module'
    case (E_SUBMODULE); word = 'submodule'
    case (E_PROGRAM); word = 'program'
    case (E_BLOCKDATA); word = 'block data'
    case (E_SUBROUTINE); word = 'subroutine'
    case (E_FUNCTION); word = 'function'
    case (E_MODPROC); word = 'module procedure'
    case (E_INTERFACE); word = 'interface'
    case (E_TYPE); word = 'type'
    case (E_NAMELIST); word = 'namelist'
    case default; word = 'file'
    end select
    if (e%iface == IFACE_EXPLICIT .and. e%implements == 0) word = 'interface'
    if (e%iface == IFACE_ABSTRACT) word = 'abstract interface'
end subroutine entity_word

!> Find where each type is used, once, so that the page of a type does not search the whole project. A
!> specific procedure counts as its generic, which often is the only one with a page. The methods of a
!> type are left out, as each of them takes it, and so are local variables.
subroutine find_type_uses(site)
    type(site_t), intent(inout) :: site     !! the site
    integer, allocatable :: generic_of(:)
    integer :: k, j, slots, parent, owner

    associate (list => site%p%list)
        allocate (site%use_slot(list%n), source=0)
        allocate (generic_of(list%n), source=0)
        slots = 0
        do k = 1, list%n
            associate (e => list%box(k)%e)
                if (e%kind == E_TYPE) then
                    slots = slots + 1
                    site%use_slot(k) = slots
                else if (e%kind == E_INTERFACE .and. allocated(e%more%modproc_ids)) then
                    do j = 1, size(e%more%modproc_ids)
                        if (e%more%modproc_ids(j) > 0) generic_of(e%more%modproc_ids(j)) = k
                    end do
                end if
            end associate
        end do
        allocate (site%type_uses(slots))
        do k = 1, list%n
            associate (v => list%box(k)%e)
                if (v%kind /= E_VARIABLE .or. v%proto_id == 0 .or. v%parent == 0) cycle
                if (site%use_slot(v%proto_id) == 0) cycle
                parent = v%parent
                associate (uses => site%type_uses(site%use_slot(v%proto_id)), up => list%box(parent)%e)
                    select case (up%kind)
                    case (E_TYPE)
                        if (parent /= v%proto_id .and. is_shown(list, parent)) call add_use(uses%components, parent)
                    case (E_MODULE, E_SUBMODULE)
                        if (is_shown(list, k)) call add_use(uses%variables, k)
                    case (E_SUBROUTINE, E_FUNCTION, E_MODPROC)
                        if (up%bound_to == v%proto_id) cycle
                        owner = parent
                        if (list%box(up%parent)%e%kind == E_INTERFACE) owner = up%parent
                        if (generic_of(parent) > 0) owner = generic_of(parent)
                        if (.not. is_shown(list, owner)) cycle
                        if (up%result == k) then
                            call add_role(uses, owner, ROLE_RESULT)
                        else if (allocated(up%more%arg_ids)) then
                            if (findloc(up%more%arg_ids, k, 1) > 0) call add_role(uses, owner, intent_role(v))
                        end if
                    end select
                end associate
            end associate
        end do
        do k = 1, slots
            associate (uses => site%type_uses(k))
                call sort_roles(list, uses)
                call sort_by_name(list, uses%components)
                call sort_by_name(list, uses%variables)
            end associate
        end do
    end associate
end subroutine find_type_uses

!> Add entity `id` to `ids`, once.
subroutine add_use(ids, id)
    integer, allocatable, intent(inout) :: ids(:)   !! the entities
    integer, intent(in) :: id                       !! the entity

    if (allocated(ids)) then
        if (any(ids == id)) return
    end if
    call push_int(ids, id)
end subroutine add_use

!> The `ROLE_*` bit of argument `v`, from its intent.
integer function intent_role(v) result(role)
    type(entity_t), intent(in) :: v     !! the argument
    character(len=:), allocatable :: word

    role = ROLE_OTHER
    if (.not. allocated(v%intent)) return
    word = lowercase(v%intent)
    select case (word)
    case ('in'); role = ROLE_IN
    case ('inout', 'in out'); role = ROLE_INOUT
    case ('out'); role = ROLE_OUT
    end select
end function intent_role

!> Add procedure `id` to the uses of a type with the bit `role`. A procedure already there, such as a
!> generic seen through another of its specific procedures, gets the bit added.
subroutine add_role(uses, id, role)
    type(type_uses_t), intent(inout) :: uses    !! the uses of the type
    integer, intent(in) :: id                   !! the procedure
    integer, intent(in) :: role                 !! a `ROLE_*` bit
    integer :: at

    if (.not. allocated(uses%procedures)) allocate (uses%procedures(0), uses%roles(0))
    at = findloc(uses%procedures, id, 1)
    if (at > 0) then
        uses%roles(at) = ior(uses%roles(at), role)
    else
        call push_int(uses%procedures, id)
        call push_int(uses%roles, role)
    end if
end subroutine add_role

!> Put the procedures of `uses`, if there are any, and their roles in the order of their names.
subroutine sort_roles(list, uses)
    type(entity_list_t), intent(in) :: list     !! the entities
    type(type_uses_t), intent(inout) :: uses    !! the uses of a type
    integer :: k, j, value, role

    if (.not. allocated(uses%procedures)) return
    do k = 2, size(uses%procedures)
        value = uses%procedures(k)
        role = uses%roles(k)
        j = k - 1
        do while (j >= 1)
            if (lowercase(list%box(uses%procedures(j))%e%name) <= lowercase(list%box(value)%e%name)) exit
            uses%procedures(j + 1) = uses%procedures(j)
            uses%roles(j + 1) = uses%roles(j)
            j = j - 1
        end do
        uses%procedures(j + 1) = value
        uses%roles(j + 1) = role
    end do
end subroutine sort_roles

!> Put `ids`, if there are any, in the order of their names.
subroutine sort_by_name(list, ids)
    type(entity_list_t), intent(in) :: list         !! the entities
    integer, allocatable, intent(inout) :: ids(:)   !! the entities to sort
    integer :: k, j, value

    if (.not. allocated(ids)) return
    do k = 2, size(ids)
        value = ids(k)
        j = k - 1
        do while (j >= 1)
            if (lowercase(list%box(ids(j))%e%name) <= lowercase(list%box(value)%e%name)) exit
            ids(j + 1) = ids(j)
            j = j - 1
        end do
        ids(j + 1) = value
    end do
end subroutine sort_by_name

!> Create the directories of the static pages.
subroutine page_directories(directory, pages)
    character(len=*), intent(in) :: directory   !! the output directory
    type(page_t), intent(in) :: pages(:)        !! the pages
    integer :: k, at, status

    do k = 1, size(pages)
        at = last_separator(pages(k)%path)
        if (at > 0) call make_directory(directory//'/page/'//pages(k)%path(:at - 1), status)
    end do
end subroutine page_directories

!> Copy the files and directories that static pages list.
subroutine copy_page_files(s, directory, pages)
    type(settings_t), intent(in) :: s           !! the settings
    character(len=*), intent(in) :: directory   !! the output directory
    type(page_t), intent(in) :: pages(:)        !! the pages
    integer :: k, j, status

    do k = 1, size(pages)
        do j = 1, size(pages(k)%copies)
            call copy_path(s%page_dir//'/'//pages(k)%copies(j)%s, directory//'/page/'//pages(k)%copies(j)%s, status)
        end do
    end do
end subroutine copy_page_files

!> Work out what pages need from the project, whatever form they are written in.
subroutine prepare_site(site, p, s, pages_in)
    type(site_t), intent(out) :: site                   !! the site
    type(project_t), intent(inout), target :: p         !! the project
    type(settings_t), intent(in), target :: s           !! the settings
    type(page_t), intent(in), target :: pages_in(:)     !! the static pages

    site%p => p
    site%s => s
    site%pages => pages_in
    call collect_lists(site)
    call locate_sources(site)
    call find_type_uses(site)
end subroutine prepare_site

!> Copy the files of the project that pages refer to.
subroutine copy_project_files(s, directory, pages)
    type(settings_t), intent(in) :: s           !! the settings
    character(len=*), intent(in) :: directory   !! the output directory
    type(page_t), intent(in) :: pages(:)        !! the static pages
    character(len=:), allocatable :: name
    integer :: status

    call copy_page_files(s, directory, pages)
    call logo_name(s, name)
    if (len(name) > 0) then
        call copy_file(s%logo, directory//'/'//name, status)
    else if (allocated(s%logo)) then
        call warn('the logo '//s%logo//' was not found, so the main page has none')
    end if
    if (allocated(s%media_dir)) then
        if (is_directory(s%media_dir)) then
            call remove_directory(directory//'/media')
            call copy_path(s%media_dir, directory//'/media', status)
        end if
    end if
end subroutine copy_project_files

end module fdoc_site
