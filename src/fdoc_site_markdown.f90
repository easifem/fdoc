module fdoc_site_markdown
!! Writing the documentation as Markdown files, one for each page of the HTML site, at the same paths
!! with `.md` in place of `.html`. Documentation is already Markdown by this point: see
!! [[markdown_to_markdown]]. There are no graphs, search or `modules.json`.
!!
!! Pages are rendered and written in parallel, so nothing that renders a page calls a function returning
!! a deferred-length string (see `example/slen_race.f90`).
use fdoc_util
use fdoc_buffer
use fdoc_model
use fdoc_settings, only: settings_t
use fdoc_project, only: project_t
use fdoc_pages, only: page_t
use fdoc_urls, only: entity_url, entity_anchor, markdown_url, is_shown, page_entity, unit_directory_of
use fdoc_progress, only: progress_start, progress_tick, progress_finish, warn
use fdoc_shell, only: make_directory, quoted_path, run_command
use fdoc_site, only: site_t, prepare_site, copy_project_files, page_directories, children_of, has_page, display_name, &
                     entity_word, wants_source, logo_name, repeats_module, sort_ids, LIST_MODULES, LIST_PROCEDURES, LIST_ABSINT, &
                     LIST_TYPES, LIST_PROGRAMS, LIST_BLOCKDATA, LIST_NAMELISTS, NUM_LISTS, LIST_FILE, LIST_TITLE, LIST_NOUN, &
                     ROLE_IN, ROLE_INOUT, ROLE_OUT, ROLE_RESULT, ROLE_OTHER
implicit none
private

public :: write_markdown_site

character, parameter :: NL = achar(10)
integer, parameter :: MAX_NESTING = 16  !! how many levels of containers a page shows

!> How a procedure uses a type, strongest last but one: the `ROLE_*` bit, the class of its colour on the
!> cards, its word on a card, the legend and the Intent column of the tables.
integer, parameter :: NUM_ROLES = 5
integer, parameter :: ROLE_BIT(NUM_ROLES) = [ROLE_IN, ROLE_INOUT, ROLE_OUT, ROLE_RESULT, ROLE_OTHER]
character(len=*), parameter :: ROLE_CLASS(NUM_ROLES) = [character(len=5) :: 'in', 'inout', 'out', 'ret', 'any']
character(len=*), parameter :: ROLE_WORD(NUM_ROLES) = [character(len=6) :: 'read', 'modify', 'fill', 'return', 'other']
character(len=*), parameter :: ROLE_KEY(NUM_ROLES) = [character(len=25) :: 'read <code>in</code>', &
                                                      'modify <code>inout</code>', 'fill <code>out</code>', 'return', &
                                                      'other']
character(len=*), parameter :: ROLE_INTENT(NUM_ROLES) = [character(len=9) :: '`in`', '`inout`', '`out`', 'result', &
                                                         'no intent']
!> The uses of a type get cards when they are at least this many modules and procedures.
integer, parameter :: MIN_CARD_MODULES = 3, MIN_CARD_PROCEDURES = 10
!> The page of a module gets cards for what it holds when it holds at least this many entities.
integer, parameter :: MIN_CARD_ENTRIES = 4
character(len=*), parameter :: DOT = ' &middot; '


contains

!> Write `text` as inline code.
subroutine add_code(text, b)
    character(len=*), intent(in) :: text    !! the text
    type(buffer_t), intent(inout) :: b      !! the Markdown

    call add(b, '`'//text//'`')
end subroutine add_code

!> Write `text` as a section heading.
subroutine add_heading(text, b)
    character(len=*), intent(in) :: text    !! the heading
    type(buffer_t), intent(inout) :: b      !! the Markdown

    call add(b, '## '//text//NL//NL)
end subroutine add_heading

!> Write an empty HTML element that a link to entity `id` can go to.
subroutine add_anchor(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity
    type(buffer_t), intent(inout) :: b      !! the Markdown

    call add(b, '<a id="')
    call entity_anchor(site%p%list, id, b)
    call add(b, '"></a>')
end subroutine add_anchor

!> Write `name` as code, linked to entity `id` if it can be, from a page one directory below the root.
subroutine link_to(site, id, name, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity, or 0
    character(len=*), intent(in) :: name    !! the text
    type(buffer_t), intent(inout) :: b      !! the Markdown
    character(len=:), allocatable :: url, link
    integer :: shown

    url = ''
    shown = 0
    if (id > 0) then
        ! the body of a separate module procedure may be shown on the page of its interface
        shown = page_entity(site%p%list, id)
        associate (e => site%p%list%box(shown)%e)
            if (is_shown(site%p%list, shown) .or. allocated(e%external_url)) call entity_url(site%p%list, shown, url)
        end associate
    end if
    if (len(url) == 0) then
        call add_code(name, b)
        return
    end if
    call add(b, '[')
    call add_code(name, b)
    if (allocated(site%p%list%box(shown)%e%external_url)) then
        call add(b, ']('//url//')')
    else
        call markdown_url(url, link)
        call add(b, '](../'//link//')')
    end if
end subroutine link_to

!> Write text as a cell of a table, which has to stay on one line. Line breaks become HTML, and lines of
!> a code block become inline code.
subroutine add_cell(text, b)
    character(len=*), intent(in) :: text    !! the text
    type(buffer_t), intent(inout) :: b      !! the table
    type(buffer_t) :: line
    character(len=:), allocatable :: piece
    integer :: first, last, at, next, k, stop_at
    logical :: code, started

    call add(b, ' ')
    first = verify(text, ' '//NL)
    last = verify(text, ' '//NL, back=.true.)
    code = .false.
    started = .false.
    at = first
    do while (at > 0 .and. at <= last)
        next = index(text(at:last), NL)
        stop_at = merge(at + next - 2, last, next > 0)
        if (starts_with(adjustl(text(at:stop_at)), '```') .or. starts_with(adjustl(text(at:stop_at)), '~~~')) then
            code = .not. code
        else
            if (started) call add(b, '<br>')
            started = .true.
            if (code) call add(line, '`')
            call add(line, text(at:stop_at))
            if (code) call add(line, '`')
            call take(line, piece)
            do k = 1, len(piece)
                if (piece(k:k) == '|') call add(b, '\')
                call add(b, piece(k:k))
            end do
        end if
        if (next == 0) exit
        at = at + next
    end do
    call add(b, ' |')
end subroutine add_cell

!> Write the contents of buffer `cell` as a cell of a table, leaving it empty.
subroutine add_buffer_cell(cell, b)
    type(buffer_t), intent(inout) :: cell   !! the text
    type(buffer_t), intent(inout) :: b      !! the table
    character(len=:), allocatable :: text

    call take(cell, text)
    call add_cell(text, b)
end subroutine add_buffer_cell

!> Write the head of a table with the columns `titles`, separated by `|`.
subroutine table_head(titles, b)
    character(len=*), intent(in) :: titles  !! the titles
    type(buffer_t), intent(inout) :: b      !! the table
    integer :: k

    call add(b, '| '//titles//' |'//NL//'|')
    do k = 1, count([(titles(k:k) == '|', k=1, len(titles))]) + 1
        call add(b, ' --- |')
    end do
    call add(b, NL)
end subroutine table_head

!> Write the type of variable `e`, with a link to its derived type if `linked` is true. Without it, the
!> result is plain Fortran, for a code block.
subroutine add_type(site, e, linked, b)
    type(site_t), intent(in) :: site        !! the site
    type(entity_t), intent(in) :: e         !! the variable
    logical, intent(in) :: linked           !! true to link, and to mark the rest as code
    type(buffer_t), intent(inout) :: b      !! the Markdown
    logical :: extra

    if (linked .and. .not. allocated(e%proto)) call add(b, '`')
    if (linked .and. allocated(e%proto) .and. (allocated(e%type_kind) .or. allocated(e%strlen))) call add(b, '`')
    call add(b, e%vartype)
    if (allocated(e%type_kind) .and. allocated(e%strlen)) then
        call add(b, '(len='//e%strlen//', kind='//e%type_kind//')')
    else if (allocated(e%type_kind)) then
        call add(b, '(kind='//e%type_kind//')')
    else if (allocated(e%strlen)) then
        call add(b, '(len='//e%strlen//')')
    else if (allocated(e%proto)) then
        call add(b, '(')
        if (linked) then
            call link_to(site, e%proto_id, e%proto(1)%s, b)
        else
            call add(b, e%proto(1)%s)
        end if
        extra = size(e%proto) > 1
        if (extra) extra = len(e%proto(2)%s) > 0
        if (extra) call add(b, '('//e%proto(2)%s//')')
        call add(b, ')')
        return
    end if
    if (linked) call add(b, '`')
end subroutine add_type

!> Write the declaration of a procedure as a code block.
subroutine signature(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the procedure
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    associate (e => site%p%list%box(id)%e)
        call add(b, '```fortran'//NL)
        if (allocated(e%attribs)) then
            do k = 1, size(e%attribs)
                call add(b, e%attribs(k)%s//' ')
            end do
        end if
        if (e%kind == E_FUNCTION .and. e%result > 0) then
            call add_type(site, site%p%list%box(e%result)%e, .false., b)
            call add(b, ' ')
        end if
        select case (e%kind)
        case (E_FUNCTION); call add(b, 'function ')
        case (E_SUBROUTINE); call add(b, 'subroutine ')
        case (E_MODPROC); call add(b, 'module procedure ')
        end select
        call add(b, e%name)
        if (allocated(e%more%args)) then
            call add(b, '(')
            do k = 1, size(e%more%args)
                if (k > 1) call add(b, ', ')
                call add(b, e%more%args(k)%s)
            end do
            call add(b, ')')
        end if
        if (e%kind == E_FUNCTION) then
            if (allocated(e%more%result_name)) then
                if (lowercase(e%more%result_name) /= lowercase(e%name)) call add(b, ' result('//e%more%result_name//')')
            end if
        end if
        if (allocated(e%more%bind_c)) call add(b, ' bind('//e%more%bind_c//')')
        call add(b, NL//'```'//NL//NL)
    end associate
end subroutine signature

!> Write the attributes of argument `e` as code.
subroutine argument_attributes(e, b)
    type(entity_t), intent(in) :: e     !! the argument
    type(buffer_t), intent(inout) :: b  !! the Markdown
    integer :: k

    if (e%parameter) call add(b, '`parameter` ')
    if (e%optional) call add(b, '`optional` ')
    do k = 1, size(e%attribs)
        call add(b, '`'//e%attribs(k)%s//'` ')
    end do
    if (allocated(e%dimension)) then
        if (index(e%dimension, '(') == 1) call add(b, '`dimension'//e%dimension//'` ')
    end if
end subroutine argument_attributes

!> Write the attributes of procedure `e` that say how it behaves, as code. Anything else is left out.
subroutine procedure_attributes(e, b)
    type(entity_t), intent(in) :: e     !! the entity
    type(buffer_t), intent(inout) :: b  !! the Markdown
    integer :: k

    if (.not. is_procedure(e%kind)) return
    if (allocated(e%attribs)) then
        do k = 1, size(e%attribs)
            select case (lowercase(e%attribs(k)%s))
            case ('pure', 'impure', 'elemental', 'recursive', 'non_recursive')
                call add(b, '`'//lowercase(e%attribs(k)%s)//'` ')
            end select
        end do
    end if
    if (allocated(e%more%bind_c)) call add(b, '`bind(C)` ')
    if (e%more%saved_state) call add(b, '`saved state` ')
    if (e%more%common_block) call add(b, '`common` ')
end subroutine procedure_attributes

!> Write a table of dummy arguments, or with `components` of other variables, such as the components of
!> a type. Those have no intent, and may have a default value and a permission.
subroutine argument_table(site, ids, components, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the variables
    logical, intent(in) :: components       !! true for variables that are not arguments
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: cell
    logical :: defaults, intents
    integer :: k

    defaults = .false.
    if (components) defaults = any([(allocated(site%p%list%box(ids(k))%e%initial), k=1, size(ids))])
    intents = .not. components
    if (intents .and. defaults) then
        call table_head('Name | Type | Intent | Attributes | Default | Description', b)
    else if (intents) then
        call table_head('Name | Type | Intent | Attributes | Description', b)
    else if (defaults) then
        call table_head('Name | Type | Attributes | Default | Description', b)
    else
        call table_head('Name | Type | Attributes | Description', b)
    end if
    do k = 1, size(ids)
        associate (e => site%p%list%box(ids(k))%e)
            call add(b, '|')
            call add_anchor(site, ids(k), cell)
            call add_code(e%name, cell)
            call add_buffer_cell(cell, b)
            if (e%kind == E_VARIABLE) then
                call add_type(site, e, .true., cell)
                call add_buffer_cell(cell, b)
                if (intents) then
                    if (allocated(e%intent)) then
                        if (len(e%intent) > 0) call add_code(e%intent, cell)
                    end if
                    call add_buffer_cell(cell, b)
                end if
                if (components .and. allocated(e%permission)) then
                    if (e%permission /= 'public') call add(cell, '`'//e%permission//'` ')
                end if
                call argument_attributes(e, cell)
                call add_buffer_cell(cell, b)
                if (defaults) then
                    if (allocated(e%initial)) then
                        if (e%points) then
                            call add_code('=> '//e%initial, cell)
                        else
                            call add_code(e%initial, cell)
                        end if
                    end if
                    call add_buffer_cell(cell, b)
                end if
                if (allocated(e%html)) then
                    call add_cell(e%html, b)
                else
                    call add(b, '  |')
                end if
            else
                ! a dummy procedure with an interface
                call add(b, ' `procedure` |')
                if (intents) call add(b, '  |')
                call add(b, '  |')
                if (defaults) call add(b, '  |')
                if (allocated(e%summary)) then
                    call add_cell(e%summary, b)
                else
                    call add(b, '  |')
                end if
            end if
            call add(b, NL)
        end associate
    end do
    call add(b, NL)
end subroutine argument_table

!> Write a table of type-bound procedures.
subroutine binding_table(site, ids, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the bindings
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: cell
    integer :: k, j

    call table_head('Name | Binds to | Attributes | Description', b)
    do k = 1, size(ids)
        associate (t => site%p%list%box(ids(k))%e)
            call add(b, '|')
            call add_anchor(site, ids(k), cell)
            call add_code(t%name, cell)
            call add_buffer_cell(cell, b)
            if (allocated(t%more%proto_text)) then
                call link_to(site, t%proto_id, t%more%proto_text, cell)
            else if (allocated(t%more%binding_ids) .and. .not. t%deferred) then
                do j = 1, size(t%more%binding_ids)
                    if (j > 1) call add(cell, ', ')
                    call link_to(site, bound_target(site, t%more%binding_ids(j)), t%more%bindings(j)%s, cell)
                end do
            end if
            call add_buffer_cell(cell, b)
            if (t%generic) call add(cell, '`generic` ')
            if (t%deferred) call add(cell, '`deferred` ')
            if (t%permission /= 'public') call add(cell, '`'//t%permission//'` ')
            do j = 1, size(t%attribs)
                call add(cell, '`'//t%attribs(j)%s//'` ')
            end do
            call add_buffer_cell(cell, b)
            if (allocated(t%html)) then
                call add_cell(t%html, b)
            else
                call add(b, '  |')
            end if
            call add(b, NL)
        end associate
    end do
    call add(b, NL)
end subroutine binding_table

!> What a generic binding to `id` links to: `id`, or if it is a specific binding that is not shown, the
!> procedure it is bound to.
pure integer function bound_target(site, id) result(item)
    type(site_t), intent(in) :: site    !! the site
    integer, intent(in) :: id           !! what the generic binding names, or 0

    item = id
    if (id <= 0) return
    if (is_shown(site%p%list, id)) return
    associate (e => site%p%list%box(id)%e)
        if (e%kind /= E_BOUNDPROC .or. e%generic .or. e%deferred) return
        if (.not. allocated(e%more%binding_ids)) return
        if (size(e%more%binding_ids) /= 1) return
        if (e%more%binding_ids(1) > 0) item = e%more%binding_ids(1)
    end associate
end function bound_target

!> Write a short entry for entity `id`.
subroutine summary_item(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: words
    character(len=:), allocatable :: text

    associate (e => site%p%list%box(id)%e)
        call add(b, '### ')
        call add_anchor(site, id, b)
        call link_to(site, id, e%name, b)
        call add(b, NL//NL)
        call procedure_attributes(e, words)
        if (allocated(e%permission)) then
            if (e%permission /= 'public') call add(words, '`'//e%permission//'` ')
        end if
        call take(words, text)
        if (len(text) > 0) call add(b, trim(text)//NL//NL)
        select case (e%kind)
        case (E_SUBROUTINE, E_FUNCTION, E_MODPROC)
            call signature(site, id, b)
        end select
        if (allocated(e%summary)) then
            if (len(e%summary) > 0) call add(b, e%summary//NL//NL)
        end if
    end associate
end subroutine summary_item

!> Write a section of short entries, if there are any.
subroutine summary_section(site, title, ids, b)
    type(site_t), intent(in) :: site        !! the site
    character(len=*), intent(in) :: title   !! the heading
    integer, intent(in) :: ids(:)           !! the entities
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    if (size(ids) == 0) return
    call add_heading(title, b)
    do k = 1, size(ids)
        call summary_item(site, ids(k), b)
    end do
end subroutine summary_section

!> Write links to `ids` as a list.
subroutine link_list(site, ids, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the entities
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    do k = 1, size(ids)
        call add(b, '- ')
        call link_to(site, ids(k), site%p%list%box(ids(k))%e%name, b)
        call add(b, NL)
    end do
    call add(b, NL)
end subroutine link_list

!> Write `words` as a list of code.
subroutine word_list(words, b)
    type(string_t), intent(in) :: words(:)  !! the words
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    do k = 1, size(words)
        call add(b, '- `'//words(k)%s//'`'//NL)
    end do
    call add(b, NL)
end subroutine word_list

!> Write the modules a unit uses, each once, however many `use` statements name it.
subroutine uses_section(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the unit
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    associate (e => site%p%list%box(id)%e)
        if (.not. allocated(e%more%uses)) return
        if (size(e%more%uses) == 0) return
        call add_heading('Uses', b)
        do k = 1, size(e%more%uses)
            if (repeats_module(e%more%uses, k)) cycle
            call add(b, '- ')
            call link_to(site, e%more%uses(k)%target, e%more%uses(k)%module, b)
            call add(b, NL)
        end do
        call add(b, NL)
    end associate
end subroutine uses_section

!> Write what a procedure or program calls.
subroutine calls_section(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the procedure
    type(buffer_t), intent(inout) :: b      !! the Markdown

    associate (e => site%p%list%box(id)%e)
        if (.not. allocated(e%call_ids)) return
        if (size(e%call_ids) == 0) return
        call add_heading('Calls', b)
        call link_list(site, e%call_ids, b)
    end associate
end subroutine calls_section

!> Write what is specific to a module, submodule, program or block data unit.
subroutine unit_body(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the unit
    type(buffer_t), intent(inout) :: b      !! the Markdown

    associate (e => site%p%list%box(id)%e)
        if (e%kind == E_SUBMODULE) then
            call add(b, 'Submodule of ')
            call link_to(site, e%ancestor_id, e%more%ancestor, b)
            call add(b, NL//NL)
        end if
        call uses_section(site, id, b)
        if (allocated(e%more%descendants)) then
            call add_heading('Submodules', b)
            call link_list(site, e%more%descendants, b)
        end if
        if (e%kind == E_PROGRAM) call calls_section(site, id, b)
    end associate
end subroutine unit_body

!> Write what is specific to a procedure.
subroutine procedure_body(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the procedure
    type(buffer_t), intent(inout) :: b      !! the Markdown

    associate (e => site%p%list%box(id)%e)
        call implementation_lines(site, id, b)
        if (allocated(e%more%arg_ids)) then
            if (size(e%more%arg_ids) > 0) then
                call add_heading('Arguments', b)
                call argument_table(site, e%more%arg_ids, .false., b)
            end if
        end if
        if (e%result > 0) then
            call add_heading('Result', b)
            call argument_table(site, [e%result], .true., b)
        end if
        call uses_section(site, id, b)
        call calls_section(site, id, b)
    end associate
end subroutine procedure_body

!> The body of separate module procedure `id`, if its page is that of both, or 0.
pure integer function merged_body(site, id) result(body)
    type(site_t), intent(in) :: site    !! the site
    integer, intent(in) :: id           !! the procedure

    body = 0
    if (.not. is_separate_interface(site%p%list, id)) return
    if (page_entity(site%p%list, site%p%list%box(id)%e%implements) == id) body = site%p%list%box(id)%e%implements
end function merged_body

!> Write where the interface and the body of separate module procedure `id` are, if it is one.
subroutine implementation_lines(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the procedure
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: other

    other = site%p%list%box(id)%e%implements
    if (other <= 0) return
    if (merged_body(site, id) > 0) then
        call add(b, '- **Interface:** ')
        call unit_and_file(site, id, b)
        call add(b, NL//'- **Implementation:** ')
        call unit_and_file(site, other, b)
    else
        if (is_separate_body(site%p%list, id)) then
            call add(b, '- **Implements:** ')
        else
            call add(b, '- **Implemented by:** ')
        end if
        call link_to(site, other, site%p%list%box(other)%e%name, b)
        call add(b, ' in ')
        call unit_and_file(site, other, b)
    end if
    call add(b, NL//NL)
end subroutine implementation_lines

!> Write the program unit that holds entity `id`, and its file, as links.
subroutine unit_and_file(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: unit, file

    unit = site%p%list%box(id)%e%parent
    do while (unit > 0)
        select case (site%p%list%box(unit)%e%kind)
        case (E_MODULE, E_SUBMODULE, E_PROGRAM, E_FILE)
            exit
        end select
        unit = site%p%list%box(unit)%e%parent
    end do
    if (unit > 0) then
        if (site%p%list%box(unit)%e%kind /= E_FILE) then
            if (site%p%list%box(unit)%e%kind == E_SUBMODULE) then
                call add(b, 'submodule ')
            else if (site%p%list%box(unit)%e%kind == E_MODULE) then
                call add(b, 'module ')
            else
                call add(b, 'program ')
            end if
            call link_to(site, unit, site%p%list%box(unit)%e%name, b)
            call add(b, ' in ')
        end if
    end if
    file = site%p%list%box(id)%e%file
    if (file > 0) call link_to(site, file, display_name(site%p%list%box(file)%e), b)
end subroutine unit_and_file

!> Write what is specific to a generic interface: the procedures in it.
subroutine interface_body(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the interface
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    associate (e => site%p%list%box(id)%e)
        call add_heading('Procedures', b)
        do k = 1, size(e%more%modproc_ids)
            if (e%more%modproc_ids(k) == 0) then
                call add(b, '### `'//e%more%modprocs(k)%s//'`'//NL//NL)
            else
                call summary_item(site, e%more%modproc_ids(k), b)
            end if
        end do
        do k = 1, size(e%children)
            if (site%p%list%box(e%children(k))%e%kind == E_NONE) cycle
            if (allocated(site%p%list%box(e%children(k))%e%more%args)) call summary_item(site, e%children(k), b)
        end do
    end associate
end subroutine interface_body

!> Write what is specific to a derived type.
subroutine type_body(site, id, variables, bindings, finals, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the type
    integer, intent(in) :: variables(:)     !! its components
    integer, intent(in) :: bindings(:)      !! its bindings
    integer, intent(in) :: finals(:)        !! its final procedures
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    associate (e => site%p%list%box(id)%e)
        if (allocated(e%more%extends)) then
            call add(b, 'Extends ')
            call link_to(site, e%extends_id, e%more%extends, b)
            call add(b, NL//NL)
        end if
        if (size(e%attribs) > 0) call word_list(e%attribs, b)
        if (size(variables) > 0) then
            call add_heading('Components', b)
            call component_cards(site, variables, b)
        end if
        if (e%constructor > 0) then
            call add_heading('Constructor', b)
            call summary_item(site, e%constructor, b)
        end if
        if (size(bindings) > 0) then
            call add_heading('Type-bound procedures', b)
            call binding_table(site, bindings, b)
        end if
        if (size(finals) > 0) then
            call add_heading('Final procedures', b)
            do k = 1, size(finals)
                call add(b, '- ')
                call link_to(site, site%p%list%box(finals(k))%e%proto_id, site%p%list%box(finals(k))%e%name, b)
                call add(b, NL)
            end do
            call add(b, NL)
        end if
        associate (uses => site%type_uses(site%use_slot(id)))
            if (allocated(uses%procedures) .or. allocated(uses%components) .or. allocated(uses%variables)) &
                call add_heading('Where it is used', b)
            if (allocated(uses%procedures)) call procedure_uses(site, id, uses%procedures, uses%roles, b)
            call use_group(site, 'Component of', uses%components, b)
            call use_group(site, 'Module variables', uses%variables, b)
        end associate
    end associate
end subroutine type_body

!> Write a group of `ids` where a type is used.
subroutine use_group(site, title, ids, b)
    type(site_t), intent(in) :: site        !! the site
    character(len=*), intent(in) :: title   !! the heading
    integer, allocatable, intent(in) :: ids(:)  !! the entities, if any
    type(buffer_t), intent(inout) :: b      !! the Markdown

    if (.not. allocated(ids)) return
    call add(b, '### '//title//' ('//trim(int_text(size(ids)))//')'//NL//NL)
    call link_list(site, ids, b)
end subroutine use_group

!> Write the procedures that take type `id` or return it, by module: a summary, cards that show how much
!> and how each module uses it, and a table for each module. The modules of its methods, named after it,
!> come first and are folded.
subroutine procedure_uses(site, id, procs, roles, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the type
    integer, intent(in) :: procs(:)         !! the procedures, in the order of their names
    integer, intent(in) :: roles(:)         !! how each of them uses the type, as `ROLE_*` bits
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer, allocatable :: unit_of(:), units(:), counts(:, :), totals(:)
    logical, allocatable :: own(:)
    integer :: k, j, u, n, modules, value, takes, returns
    logical :: swap

    n = size(procs)
    allocate (unit_of(n), units(0))
    do k = 1, n
        unit_of(k) = unit_directory_of(site%p%list, procs(k))
        if (findloc(units, unit_of(k), 1) == 0) units = [units, unit_of(k)]
    end do
    ! the busiest modules first, then by name, and procedures outside modules last
    do k = 2, size(units)
        value = units(k)
        j = k - 1
        do while (j >= 1)
            swap = unit_before(site, value, units(j), count(unit_of == value), count(unit_of == units(j)))
            if (.not. swap) exit
            units(j + 1) = units(j)
            j = j - 1
        end do
        units(j + 1) = value
    end do
    allocate (counts(NUM_ROLES, size(units)), source=0)
    do k = 1, n
        u = findloc(units, unit_of(k), 1)
        counts(main_role(roles(k)), u) = counts(main_role(roles(k)), u) + 1
    end do
    totals = sum(counts, dim=1)
    allocate (own(size(units)))
    do u = 1, size(units)
        own(u) = .false.
        if (units(u) > 0) own(u) = own_module(site%p%list%box(id)%e%name, site%p%list%box(units(u))%e%name) > 0
    end do
    modules = count(units > 0)

    call add(b, '**'//trim(int_text(n))//'** '//trim(merge('procedure ', 'procedures', n == 1)))
    if (modules > 0) call add(b, ' in **'//trim(int_text(modules))//'** '//trim(merge('module ', 'modules', modules == 1)))
    takes = count(iand(roles, not(ROLE_RESULT)) /= 0)
    returns = count(iand(roles, ROLE_RESULT) /= 0)
    if (returns == 0) then
        call add(b, ' '//trim(merge('takes', 'take ', n == 1))//' `'//site%p%list%box(id)%e%name//'`.'//NL//NL)
    else if (takes == 0) then
        call add(b, ' '//trim(merge('returns', 'return ', n == 1))//' `'//site%p%list%box(id)%e%name//'`.'//NL//NL)
    else
        call add(b, ' use `'//site%p%list%box(id)%e%name//'`: **'//trim(int_text(takes))//'** '// &
                 trim(merge('takes', 'take ', takes == 1))//' it and **'//trim(int_text(returns))//'** '// &
                 trim(merge('returns', 'return ', returns == 1))//' it.'//NL//NL)
    end if

    if (size(units) >= MIN_CARD_MODULES .and. n >= MIN_CARD_PROCEDURES) &
        call use_cards(site, id, units, counts, own, b)

    if (any(own)) then
        call add(b, '<details class="fx-own">'//NL//'<summary>Its methods: '// &
                 trim(int_text(count(own)))//' '//trim(merge('module ', 'modules', count(own) == 1))//', '// &
                 trim(int_text(sum(totals, mask=own)))//' '//trim(merge('procedure ', 'procedures', sum(totals, mask=own) == 1))// &
                 '</summary>'//NL//NL)
        do u = 1, size(units)
            if (own(u)) call use_table(site, units(u), pack(procs, unit_of == units(u)), pack(roles, unit_of == units(u)), b)
        end do
        call add(b, '</details>'//NL//NL)
    end if
    if (.not. all(own)) then
        call add(b, '### Used by other modules'//NL//NL)
        do u = 1, size(units)
            if (.not. own(u)) call use_table(site, units(u), pack(procs, unit_of == units(u)), &
                                             pack(roles, unit_of == units(u)), b)
        end do
    end if
end subroutine procedure_uses

!> True if module `a`, with `na` procedures that use a type, goes before module `b`, with `nb`: busier
!> first, then by name, and 0, the procedures outside modules, last.
logical function unit_before(site, a, b, na, nb) result(before)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: a                !! the first module, or 0
    integer, intent(in) :: b                !! the second module, or 0
    integer, intent(in) :: na               !! how many procedures of `a` use the type
    integer, intent(in) :: nb               !! how many procedures of `b` use the type
    integer :: k

    if (a == 0 .or. b == 0) then
        before = b == 0 .and. a /= 0
        return
    end if
    if (na /= nb) then
        before = na > nb
        return
    end if
    associate (x => site%p%list%box(a)%e%name, y => site%p%list%box(b)%e%name)
        do k = 1, min(len(x), len(y))
            if (lower_char(x(k:k)) /= lower_char(y(k:k))) then
                before = lower_char(x(k:k)) < lower_char(y(k:k))
                return
            end if
        end do
        before = len(x) < len(y)
    end associate
end function unit_before

!> The strongest use among the `ROLE_*` bits `role`, as a position in `ROLE_BIT`: returning it, then
!> filling, modifying and reading it.
pure integer function main_role(role) result(r)
    integer, intent(in) :: role     !! the bits

    do r = 4, 1, -1
        if (iand(role, ROLE_BIT(r)) /= 0) return
    end do
    r = NUM_ROLES
end function main_role

!> The length of the name of type `type_name` that starts the name of module `module_name`, as in
!> `FEVariable_` and `FEVariable_GetMethod`, or 0 if the module is not named after the type.
pure integer function own_module(type_name, module_name) result(stem)
    character(len=*), intent(in) :: type_name       !! the type
    character(len=*), intent(in) :: module_name     !! the module
    integer :: k

    stem = len_trim(type_name)
    do while (stem > 0)
        if (type_name(stem:stem) /= '_') exit
        stem = stem - 1
    end do
    if (stem < 2 .or. len(module_name) <= stem) then
        stem = 0
        return
    end if
    do k = 1, stem
        if (lower_char(type_name(k:k)) /= lower_char(module_name(k:k))) then
            stem = 0
            return
        end if
    end do
end function own_module

!> Write the cards of the modules `units` that use type `id`, with `counts` procedures of each role:
!> first those named after the type, `own`, then the others.
subroutine use_cards(site, id, units, counts, own, b)
    type(site_t), intent(in) :: site            !! the site
    integer, intent(in) :: id                   !! the type
    integer, intent(in) :: units(:)             !! the modules, or 0 for procedures outside modules
    integer, intent(in) :: counts(:, :)         !! for each module, the procedures of each role
    logical, intent(in) :: own(:)               !! for each module, true if it is named after the type
    type(buffer_t), intent(inout) :: b          !! the Markdown
    integer :: r, u, group, top
    logical :: mine

    top = maxval(sum(counts, dim=1))
    call add(b, '<div class="fx-uses">'//NL//'<div class="fx-legend">')
    do r = 1, NUM_ROLES
        if (any(counts(r, :) > 0)) call add(b, '<span><i class="fx-'//trim(ROLE_CLASS(r))//'"></i>'// &
                                            trim(ROLE_KEY(r))//'</span>')
    end do
    call add(b, '</div>'//NL)
    do group = 1, 2
        mine = group == 1
        if (.not. any(own .eqv. mine)) cycle
        call add(b, '<div class="fx-group"><span>'//trim(merge('Its methods          ', 'Used by other modules', mine))// &
                 '</span><span class="fx-count">'//trim(int_text(count(own .eqv. mine)))//' '// &
                 trim(merge('module ', 'modules', count(own .eqv. mine) == 1))//DOT// &
                 trim(int_text(sum(counts, mask=spread(own .eqv. mine, 1, NUM_ROLES))))//' procedures</span></div>'//NL)
        call add(b, '<div class="fx-grid">')
        do u = 1, size(units)
            if (own(u) .eqv. mine) call use_card(site, id, units(u), counts(:, u), top, b)
        end do
        call add(b, '</div>'//NL)
    end do
    call add(b, '</div>'//NL//NL)
end subroutine use_cards

!> Write the card of module `unit`, with `counts` procedures of each role, beside a module with `top`.
subroutine use_card(site, id, unit, counts, top, b)
    type(site_t), intent(in) :: site            !! the site
    integer, intent(in) :: id                   !! the type
    integer, intent(in) :: unit                 !! the module, or 0 for procedures outside modules
    integer, intent(in) :: counts(:)            !! the procedures of each role
    integer, intent(in) :: top                  !! the most procedures of any module
    type(buffer_t), intent(inout) :: b          !! the Markdown
    integer :: r, stem
    logical :: first

    call add(b, '<a class="fx-card" href="#')
    call use_anchor(site, unit, b)
    call add(b, '"><span class="fx-head"><span class="fx-name">')
    if (unit == 0) then
        call add(b, 'Outside modules')
    else
        associate (name => site%p%list%box(unit)%e%name)
            stem = own_module(site%p%list%box(id)%e%name, name)
            if (stem > 0) then
                if (name(stem + 1:stem + 1) /= '_') stem = 0
            end if
            if (stem > 0) call add(b, '<span class="fx-stem">'//name(:stem + 1)//'</span>')
            call broken_name(name(stem + merge(2, 1, stem > 0):), b)
        end associate
    end if
    call add(b, '</span><span class="fx-total">'//trim(int_text(sum(counts)))//'</span></span>'// &
             '<span class="fx-track"><span class="fx-bar" style="width:'// &
             trim(int_text(max(1, nint(100.0*sum(counts)/max(1, top)))))//'%">')
    do r = 1, NUM_ROLES
        if (counts(r) > 0) call add(b, '<span class="fx-'//trim(ROLE_CLASS(r))//'" style="flex:'// &
                                    trim(int_text(counts(r)))//'"></span>')
    end do
    call add(b, '</span></span><span class="fx-detail">')
    first = .true.
    do r = 1, NUM_ROLES
        if (counts(r) == 0) cycle
        if (.not. first) call add(b, DOT)
        first = .false.
        call add(b, trim(int_text(counts(r)))//' '//trim(ROLE_WORD(r)))
    end do
    call add(b, '</span></a>')
end subroutine use_card

!> Write `name` with places to break it, after `_` and between words of camel case, never inside a word.
subroutine broken_name(name, b)
    character(len=*), intent(in) :: name    !! the name
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    do k = 1, len(name)
        if (k > 1) then
            if (name(k - 1:k - 1) == '_' .or. (is_upper(name(k:k)) .and. .not. is_upper(name(k - 1:k - 1)) .and. &
                                                name(k - 1:k - 1) /= '_')) call add(b, '<wbr>')
        end if
        call add(b, name(k:k))
    end do
contains
    !> True if `c` is an uppercase letter.
    pure logical function is_upper(c)
        character, intent(in) :: c  !! the character
        is_upper = c >= 'A' .and. c <= 'Z'
    end function is_upper
end subroutine broken_name

!> Write the anchor of the table of module `unit` on the page of a type.
subroutine use_anchor(site, unit, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: unit             !! the module, or 0 for procedures outside modules
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    if (unit == 0) then
        call add(b, 'use-outside')
    else if (allocated(site%p%list%box(unit)%e%page)) then
        call add(b, 'use-'//site%p%list%box(unit)%e%page)
    else
        call add(b, 'use-')
        associate (name => site%p%list%box(unit)%e%name)
            do k = 1, len(name)
                call add(b, lower_char(name(k:k)))
            end do
        end associate
    end if
end subroutine use_anchor

!> Write the table of the procedures `procs` of module `unit` that use a type, with how they use it.
subroutine use_table(site, unit, procs, roles, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: unit             !! the module, or 0 for procedures outside modules
    integer, intent(in) :: procs(:)         !! the procedures
    integer, intent(in) :: roles(:)         !! how each of them uses the type, as `ROLE_*` bits
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: cell
    integer :: k, r
    logical :: first

    call add(b, '<a id="')
    call use_anchor(site, unit, b)
    call add(b, '"></a>**')
    if (unit == 0) then
        call add(b, 'Outside modules')
    else
        call link_to(site, unit, site%p%list%box(unit)%e%name, b)
    end if
    call add(b, '** ('//trim(int_text(size(procs)))//')'//NL//NL)
    call table_head('Procedure | Intent | Description', b)
    do k = 1, size(procs)
        call add(b, '|')
        call link_to(site, procs(k), site%p%list%box(procs(k))%e%name, cell)
        call add_buffer_cell(cell, b)
        first = .true.
        do r = 1, NUM_ROLES
            if (iand(roles(k), ROLE_BIT(r)) == 0) cycle
            if (.not. first) call add(cell, ', ')
            first = .false.
            call add(cell, trim(ROLE_INTENT(r)))
        end do
        call add_buffer_cell(cell, b)
        if (allocated(site%p%list%box(procs(k))%e%summary)) then
            call add_cell(site%p%list%box(procs(k))%e%summary, b)
        else
            call add_cell('', b)
        end if
        call add(b, NL)
    end do
    call add(b, NL)
end subroutine use_table

!> Write cards for what a module holds, by kind, with one card for each name: several interfaces or
!> procedures of the same name, such as the blocks of one generic, share a card.
subroutine overview_cards(site, types, interfaces, abstracts, functions, subroutines, implementations, b)
    type(site_t), intent(in) :: site                !! the site
    integer, intent(in) :: types(:)                 !! the types
    integer, intent(in) :: interfaces(:)            !! the interfaces
    integer, intent(in) :: abstracts(:)             !! the abstract interfaces
    integer, intent(in) :: functions(:)             !! the functions
    integer, intent(in) :: subroutines(:)           !! the subroutines
    integer, intent(in) :: implementations(:)       !! the module procedures
    type(buffer_t), intent(inout) :: b              !! the Markdown

    if (size(types) + size(interfaces) + size(abstracts) + size(functions) + size(subroutines) + &
        size(implementations) < MIN_CARD_ENTRIES) return
    call add_heading('Overview', b)
    call add(b, '<div class="fx-uses fx-overview">'//NL)
    call overview_group(site, 'Types', types, b)
    call overview_group(site, 'Interfaces', interfaces, b)
    call overview_group(site, 'Abstract interfaces', abstracts, b)
    call overview_group(site, 'Functions', functions, b)
    call overview_group(site, 'Subroutines', subroutines, b)
    call overview_group(site, 'Module procedures', implementations, b)
    call add(b, '</div>'//NL//NL)
end subroutine overview_cards

!> Write the cards of the entities `ids` of one kind under `title`, in their order, with the entities of
!> the same name on the card of the first of them.
subroutine overview_group(site, title, ids, b)
    type(site_t), intent(in) :: site        !! the site
    character(len=*), intent(in) :: title   !! the kind
    integer, intent(in) :: ids(:)           !! the entities
    type(buffer_t), intent(inout) :: b      !! the Markdown
    logical :: seen(size(ids))
    logical :: same(size(ids))
    integer :: k, j

    if (size(ids) == 0) return
    seen = .false.
    do k = 1, size(ids)
        do j = 1, k - 1
            if (same_name(site%p%list%box(ids(k))%e%name, site%p%list%box(ids(j))%e%name)) then
                seen(k) = .true.
                exit
            end if
        end do
    end do
    call add(b, '<div class="fx-group"><span>'//title//'</span><span class="fx-count">'// &
             trim(int_text(count(.not. seen))))
    if (any(seen)) call add(b, DOT//trim(int_text(size(ids)))//' entries')
    call add(b, '</span></div>'//NL//'<div class="fx-grid">')
    do k = 1, size(ids)
        if (seen(k)) cycle
        same = [(same_name(site%p%list%box(ids(j))%e%name, site%p%list%box(ids(k))%e%name), j=1, size(ids))]
        call overview_card(site, pack(ids, same), b)
    end do
    call add(b, '</div>'//NL)
end subroutine overview_group

!> True if `a` and `b` are the same name, in any case.
pure logical function same_name(a, b)
    character(len=*), intent(in) :: a       !! the first name
    character(len=*), intent(in) :: b       !! the second name
    integer :: k

    same_name = len(a) == len(b)
    if (.not. same_name) return
    do k = 1, len(a)
        if (lower_char(a(k:k)) /= lower_char(b(k:k))) then
            same_name = .false.
            return
        end if
    end do
end function same_name

!> Write the card of the entities `ids`, which share a name. One links to its page, and several to the
!> first of their sections on the page of the module.
subroutine overview_card(site, ids, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the entities
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: words
    character(len=:), allocatable :: url, link, text
    integer, allocatable :: components(:), bindings(:)
    integer :: k, summary
    logical :: first

    url = ''
    if (size(ids) == 1) call entity_url(site%p%list, ids(1), url)
    call add(b, '<a class="fx-card" href="')
    if (len(url) > 0) then
        call markdown_url(url, link)
        call add(b, '../')
        call html_escape(link, b, .true.)
    else
        call add(b, '#')
        call entity_anchor(site%p%list, ids(1), b)
    end if
    call add(b, '"><span class="fx-head"><span class="fx-name">')
    call broken_name(site%p%list%box(ids(1))%e%name, b)
    call add(b, '</span></span>')
    summary = 0
    do k = 1, size(ids)
        if (.not. allocated(site%p%list%box(ids(k))%e%summary)) cycle
        if (len_trim(site%p%list%box(ids(k))%e%summary) == 0) cycle
        summary = ids(k)
        exit
    end do
    if (summary > 0) then
        call plain_text(site%p%list%box(summary)%e%summary, text)
        call add(b, '<span class="fx-sum">')
        call html_escape(text, b, .false.)
        call add(b, '</span>')
    end if
    ! what else there is to say, as `12 versions · pure`
    first = .true.
    if (size(ids) > 1) call detail(trim(int_text(size(ids)))//' versions')
    associate (e => site%p%list%box(ids(1))%e)
        if (e%kind == E_TYPE) then
            call children_of(site, ids(1), 1, components)
            call children_of(site, ids(1), 7, bindings)
            if (size(components) > 0) call detail(trim(int_text(size(components)))//' '// &
                                                  trim(merge('component ', 'components', size(components) == 1)))
            if (size(bindings) > 0) call detail(trim(int_text(size(bindings)))//' '// &
                                                trim(merge('method ', 'methods', size(bindings) == 1)))
        else
            call procedure_attributes(e, words)
            call take(words, text)
            do k = 1, len(text)
                if (text(k:k) /= '`') call add(words, text(k:k))
            end do
            call take(words, text)
            if (len_trim(text) > 0) call detail(trim(text))
        end if
    end associate
    if (.not. first) call add(b, '</span>')
    call add(b, '</a>')

contains

    !> Write one more thing about the entities, after a dot.
    subroutine detail(piece)
        character(len=*), intent(in) :: piece   !! what to write

        if (first) then
            call add(b, '<span class="fx-detail">')
            first = .false.
        else
            call add(b, DOT)
        end if
        call add(b, piece)
    end subroutine detail
end subroutine overview_card

!> Write the components `ids` of a type as cards: the name, the type, attributes and default value, and the
!> description. The parts of a card are Markdown, between blank lines, so that links, code and math in
!> them are read as Markdown inside the HTML of the card.
subroutine component_cards(site, ids, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the components
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: line
    character(len=:), allocatable :: text
    integer :: k

    call add(b, '<div class="fx-comps">'//NL//NL)
    do k = 1, size(ids)
        associate (e => site%p%list%box(ids(k))%e)
            call add(b, '<div class="fx-comp">'//NL//NL)
            call add_anchor(site, ids(k), b)
            call add(b, '**')
            call add_code(e%name, b)
            call add(b, '**'//NL//NL)
            if (e%kind == E_VARIABLE) then
                call add_type(site, e, .true., line)
                call add(line, ' ')
                if (allocated(e%permission)) then
                    if (e%permission /= 'public') call add(line, '`'//e%permission//'` ')
                end if
                call argument_attributes(e, line)
                if (allocated(e%initial)) then
                    call add(line, '= ')
                    if (e%points) then
                        call add_code('=> '//e%initial, line)
                    else
                        call add_code(e%initial, line)
                    end if
                end if
            else
                ! a procedure pointer with an interface
                call add(line, '`procedure`')
            end if
            call take(line, text)
            call add(b, trim(text)//NL//NL)
            if (e%kind == E_VARIABLE .and. allocated(e%html)) then
                if (len_trim(e%html) > 0) call add(b, trim(e%html)//NL//NL)
            else if (e%kind /= E_VARIABLE .and. allocated(e%summary)) then
                if (len_trim(e%summary) > 0) call add(b, trim(e%summary)//NL//NL)
            end if
            call add(b, '</div>'//NL//NL)
        end associate
    end do
    call add(b, '</div>'//NL//NL)
end subroutine component_cards

!> Write what is specific to a source file.
subroutine file_body(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the file
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer, allocatable :: units(:)
    integer :: k

    associate (e => site%p%list%box(id)%e)
        allocate (units(0))
        do k = 1, size(e%children)
            select case (site%p%list%box(e%children(k))%e%kind)
            case (E_MODULE, E_SUBMODULE, E_PROGRAM, E_BLOCKDATA, E_SUBROUTINE, E_FUNCTION)
                call push_int(units, e%children(k))
            end select
        end do
        call summary_section(site, 'Contents', units, b)
    end associate
end subroutine file_body

!> Write enumerations.
subroutine enum_sections(site, ids, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the enumerations
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    if (size(ids) == 0) return
    call add_heading('Enumerations', b)
    do k = 1, size(ids)
        call add_anchor(site, ids(k), b)
        call add(b, NL//NL)
        call argument_table(site, site%p%list%box(ids(k))%e%children, .true., b)
    end do
end subroutine enum_sections

!> Write common blocks.
subroutine common_sections(site, ids, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: ids(:)           !! the common blocks
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    if (size(ids) == 0) return
    call add_heading('Common blocks', b)
    do k = 1, size(ids)
        associate (e => site%p%list%box(ids(k))%e)
            call add(b, '### ')
            call add_anchor(site, ids(k), b)
            call add_code(e%name, b)
            call add(b, NL//NL)
            if (allocated(e%html)) call add(b, e%html//NL//NL)
            call word_list(e%more%args, b)
        end associate
    end do
end subroutine common_sections

!> Write `code` as a code block, with a fence longer than any run of backticks in it.
subroutine code_block(code, b)
    character(len=*), intent(in) :: code    !! the code
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k, run, longest

    longest = 2
    run = 0
    do k = 1, len(code)
        if (code(k:k) == '`') then
            run = run + 1
            longest = max(longest, run)
        else
            run = 0
        end if
    end do
    call add(b, repeat('`', longest + 1)//'fortran'//NL)
    call add(b, code)
    if (len(code) > 0) then
        if (code(len(code):len(code)) /= NL) call add(b, NL)
    end if
    call add(b, repeat('`', longest + 1)//NL//NL)
end subroutine code_block

!> Write the source of entity `id`, if it is wanted.
subroutine source_section(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: body

    associate (e => site%p%list%box(id)%e)
        select case (e%kind)
        case (E_FILE)
            if (site%s%incl_src .and. allocated(e%source_text)) then
                call add_heading('Source', b)
                call code_block(e%source_text, b)
            end if
        case (E_SUBROUTINE, E_FUNCTION, E_MODPROC, E_TYPE)
            body = merged_body(site, id)
            if (body == 0) then
                if (.not. wants_source(site, id) .or. e%source_first == 0) return
                call add_heading('Source', b)
                call code_block(site%p%list%box(e%file)%e%source_text(e%source_first:e%source_last), b)
                return
            end if
            if (.not. wants_source(site, id) .and. .not. wants_source(site, body)) return
            call add_heading('Source', b)
            if (wants_source(site, id)) call code_part(id, 'Interface')
            if (wants_source(site, body)) call code_part(body, 'Implementation')
        end select
    end associate

contains

    !> Write the code of entity `k` under `title`, if it was found.
    subroutine code_part(k, title)
        integer, intent(in) :: k                !! the entity
        character(len=*), intent(in) :: title   !! the heading
        associate (c => site%p%list%box(k)%e)
            if (c%source_first == 0) return
            call add(b, '### '//title//NL//NL)
            call code_block(site%p%list%box(c%file)%e%source_text(c%source_first:c%source_last), b)
        end associate
    end subroutine code_part
end subroutine source_section

!> Write the entities that hold entity `id`, if any, as a path of links.
subroutine breadcrumbs(site, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: chain(MAX_NESTING)
    integer :: k, n, up

    n = 0
    up = site%p%list%box(id)%e%parent
    do while (up > 0 .and. n < MAX_NESTING)
        n = n + 1
        chain(n) = up
        up = site%p%list%box(up)%e%parent
    end do
    if (n == 0) return
    do k = n, 1, -1
        call link_to(site, chain(k), display_name(site%p%list%box(chain(k))%e), b)
        if (k > 1) call add(b, ' > ')
    end do
    call add(b, NL//NL)
end subroutine breadcrumbs

!> Write the YAML front matter that starts each page, for Hugo: its `title`, the shorter `link_title`
!> for menus, a `description` from the Markdown `summary`, and under `params` what the page is (`kind`)
!> and the program unit it belongs to (`unit`, whose page is `unit_page`). Empty values are left out.
subroutine front_matter(title, link_title, kind, summary, unit, unit_page, b)
    character(len=*), intent(in) :: title       !! the title
    character(len=*), intent(in) :: link_title  !! the title in menus
    character(len=*), intent(in) :: kind        !! what the page is, such as `subroutine` or `list`
    character(len=*), intent(in) :: summary     !! the summary, as Markdown
    character(len=*), intent(in) :: unit        !! the name of the unit it belongs to
    character(len=*), intent(in) :: unit_page   !! the page of that unit, without `.md`
    type(buffer_t), intent(inout) :: b          !! the Markdown
    character(len=:), allocatable :: description

    call add(b, '---'//NL)
    call yaml_pair('title', title, 0, b)
    call yaml_pair('linkTitle', link_title, 0, b)
    call plain_text(summary, description)
    call yaml_pair('description', description, 0, b)
    if (len(kind) > 0 .or. len(unit) > 0) then
        call add(b, 'params:'//NL)
        call yaml_pair('kind', kind, 2, b)
        call yaml_pair('unit', unit, 2, b)
        call yaml_pair('unit_page', unit_page, 2, b)
    end if
    call add(b, '---'//NL//NL)
end subroutine front_matter

!> Write `key: "value"` as YAML, indented by `indent` spaces, unless `value` is empty.
subroutine yaml_pair(key, value, indent, b)
    character(len=*), intent(in) :: key     !! the key
    character(len=*), intent(in) :: value   !! the value
    integer, intent(in) :: indent           !! the indentation
    type(buffer_t), intent(inout) :: b      !! the Markdown
    integer :: k

    if (len(value) == 0) return
    call add(b, repeat(' ', indent)//key//': "')
    do k = 1, len(value)
        select case (value(k:k))
        case ('"', '\')
            call add(b, '\'//value(k:k))
        case default
            if (iachar(value(k:k)) < 32) then
                call add(b, ' ')
            else
                call add(b, value(k:k))
            end if
        end select
    end do
    call add(b, '"'//NL)
end subroutine yaml_pair

!> The text of Markdown `markdown` on one line, for a description: links become their text, and HTML
!> tags, backticks and `**` are dropped.
recursive subroutine plain_text(markdown, text)
    character(len=*), intent(in) :: markdown            !! the Markdown
    character(len=:), allocatable, intent(out) :: text  !! the text
    type(buffer_t) :: b
    character(len=:), allocatable :: whole, inner
    integer :: k, close, finish
    logical :: space

    k = 1
    space = .false.
    do while (k <= len(markdown))
        select case (markdown(k:k))
        case (' ', achar(9), achar(10), achar(13))
            space = .true.
            k = k + 1
            cycle
        end select
        if (space) call add(b, ' ')
        space = .false.
        select case (markdown(k:k))
        case ('[')
            ! a link: keep its text
            close = index(markdown(k:), '](')
            finish = 0
            if (close > 0) finish = index(markdown(k + close:), ')')
            if (close > 0 .and. finish > 0 .and. index(markdown(k:k + close), achar(10)) == 0) then
                call plain_text(markdown(k + 1:k + close - 2), inner)
                call add(b, inner)
                k = k + close + finish
                cycle
            end if
            call add(b, '[')
        case ('!')
            if (k == len(markdown)) then
                call add(b, '!')
            else if (markdown(k + 1:k + 1) /= '[') then
                call add(b, '!')
            end if
        case ('<')
            ! an HTML tag
            if (k < len(markdown)) then
                if (verify(markdown(k + 1:k + 1), 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ/') == 0) then
                    finish = index(markdown(k:), '>')
                    if (finish > 0) then
                        k = k + finish
                        cycle
                    end if
                end if
            end if
            call add(b, '<')
        case ('`')
        case ('*')
            if (k < len(markdown)) then
                if (markdown(k + 1:k + 1) == '*') then
                    k = k + 2
                    cycle
                end if
            end if
            call add(b, '*')
        case default
            call add(b, markdown(k:k))
        end select
        k = k + 1
    end do
    call take(b, whole)
    text = trim(adjustl(whole))
end subroutine plain_text

!> The program unit that holds entity `id`, or that submodule `id` extends, and its page without `.md`, or
!> `''` if there is none.
subroutine owning_unit(site, id, name, page)
    type(site_t), intent(in) :: site                    !! the site
    integer, intent(in) :: id                           !! the entity
    character(len=:), allocatable, intent(out) :: name  !! the name of the unit
    character(len=:), allocatable, intent(out) :: page  !! its page
    integer :: unit

    name = ''
    page = ''
    unit = site%p%list%box(id)%e%parent
    ! a submodule belongs to the module or submodule it extends
    if (site%p%list%box(id)%e%kind == E_SUBMODULE) then
        unit = site%p%list%box(id)%e%parent_submodule_id
        if (unit == 0) unit = site%p%list%box(id)%e%ancestor_id
    end if
    do while (unit > 0)
        select case (site%p%list%box(unit)%e%kind)
        case (E_MODULE, E_SUBMODULE, E_PROGRAM, E_BLOCKDATA)
            exit
        end select
        unit = site%p%list%box(unit)%e%parent
    end do
    if (unit <= 0) return
    if (.not. is_shown(site%p%list, unit)) return
    name = site%p%list%box(unit)%e%name
    call entity_url(site%p%list, unit, page)
    if (ends_with(page, '.html')) page = page(:len(page) - 5)
end subroutine owning_unit

!> Write the title of the page of entity `id`, what is known about it, and its documentation.
subroutine entity_title(site, id, word, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: id               !! the entity
    character(len=*), intent(in) :: word    !! what it is
    type(buffer_t), intent(inout) :: b      !! the Markdown
    type(buffer_t) :: words
    character(len=:), allocatable :: text, unit, unit_page, summary
    integer :: k

    associate (e => site%p%list%box(id)%e)
        call owning_unit(site, id, unit, unit_page)
        summary = ''
        if (allocated(e%summary)) summary = e%summary
        call front_matter(word//' '//display_name(e), display_name(e), word, summary, unit, unit_page, b)
        call breadcrumbs(site, id, b)
        call procedure_attributes(e, words)
        if (allocated(e%permission)) then
            if (e%permission /= 'public' .and. e%kind /= E_MODULE .and. e%kind /= E_SUBMODULE .and. e%kind /= E_FILE .and. &
                e%kind /= E_PROGRAM) call add(words, '`'//e%permission//'` ')
        end if
        call take(words, text)
        if (len(text) > 0) call add(b, trim(text)//NL//NL)
        k = 0
        do while (k < size(e%meta))
            k = k + 1
            select case (e%meta(k)%key)
            case ('author', 'date', 'version', 'since', 'license', 'category')
                call add(words, '- **'//e%meta(k)%key//':** '//join(e%meta(k)%values, ' ')//NL)
            case ('deprecated')
                call add(words, '- **deprecated**'//NL)
            end select
        end do
        call take(words, text)
        if (len(text) > 0) call add(b, text//NL)
        select case (e%kind)
        case (E_SUBROUTINE, E_FUNCTION, E_MODPROC)
            call signature(site, id, b)
        end select
        if (allocated(e%html)) then
            if (len(e%html) > 0) call add(b, e%html//NL//NL)
        end if
        k = merged_body(site, id)
        if (k > 0) then
            if (allocated(site%p%list%box(k)%e%html)) then
                if (len(site%p%list%box(k)%e%html) > 0) call add(b, site%p%list%box(k)%e%html//NL//NL)
            end if
        end if
    end associate
end subroutine entity_title

!> Render the page of entity `id`.
subroutine entity_page(site, id, text)
    type(site_t), intent(in) :: site                    !! the site
    integer, intent(in) :: id                           !! the entity
    character(len=:), allocatable, intent(out) :: text  !! the page
    type(buffer_t) :: b
    integer, allocatable :: variables(:), functions(:), subroutines(:), interfaces(:), abstracts(:), types(:)
    integer, allocatable :: bindings(:), finals(:), lists(:), blocks(:), implementations(:), enums(:)
    character(len=:), allocatable :: word

    call children_of(site, id, 1, variables)
    call children_of(site, id, 2, functions)
    call children_of(site, id, 3, subroutines)
    call children_of(site, id, 4, interfaces)
    call children_of(site, id, 5, abstracts)
    call children_of(site, id, 6, types)
    call children_of(site, id, 7, bindings)
    call children_of(site, id, 8, finals)
    call children_of(site, id, 9, lists)
    call children_of(site, id, 10, blocks)
    call children_of(site, id, 11, enums)
    call children_of(site, id, 12, implementations)
    call implemented_here(site, id, implementations)

    associate (e => site%p%list%box(id)%e)
        call entity_word(e, word)
        call entity_title(site, id, word, b)
        select case (e%kind)
        case (E_SUBROUTINE, E_FUNCTION, E_MODPROC)
            call procedure_body(site, id, b)
        case (E_INTERFACE)
            call interface_body(site, id, b)
        case (E_TYPE)
            call type_body(site, id, variables, bindings, finals, b)
        case (E_NAMELIST)
            if (allocated(e%more%args)) then
                call add_heading('Variables', b)
                call word_list(e%more%args, b)
            end if
        case (E_FILE)
            call file_body(site, id, b)
        case default
            call unit_body(site, id, b)
        end select

        if (e%kind == E_MODULE .or. e%kind == E_SUBMODULE) &
            call overview_cards(site, types, interfaces, abstracts, functions, subroutines, implementations, b)
        if (e%kind /= E_FILE .and. e%kind /= E_INTERFACE .and. e%kind /= E_TYPE .and. e%kind /= E_NAMELIST) then
            if (size(variables) > 0) then
                call add_heading('Variables', b)
                call argument_table(site, variables, .true., b)
            end if
            call enum_sections(site, enums, b)
            call common_sections(site, blocks, b)
            call summary_section(site, 'Interfaces', interfaces, b)
            call summary_section(site, 'Abstract interfaces', abstracts, b)
            call summary_section(site, 'Types', types, b)
            call summary_section(site, 'Namelists', lists, b)
            call summary_section(site, 'Functions', functions, b)
            call summary_section(site, 'Subroutines', subroutines, b)
            call summary_section(site, 'Module procedures', implementations, b)
        end if
        call source_section(site, id, b)
    end associate
    call finish_page(b, text)
end subroutine entity_page

!> Add to `ids` the procedures whose bodies are in unit `id` but are shown on the pages of their interfaces
!> in other units. An interface in `id` itself is already listed there.
subroutine implemented_here(site, id, ids)
    type(site_t), intent(in) :: site                !! the site
    integer, intent(in) :: id                       !! the unit
    integer, allocatable, intent(inout) :: ids(:)   !! the procedures
    integer :: k, shown, unit

    associate (e => site%p%list%box(id)%e)
        if (e%kind /= E_MODULE .and. e%kind /= E_SUBMODULE) return
        do k = 1, size(e%children)
            shown = page_entity(site%p%list, e%children(k))
            if (shown == e%children(k)) cycle
            unit = site%p%list%box(shown)%e%parent
            do while (unit > 0)
                if (site%p%list%box(unit)%e%kind == E_MODULE .or. site%p%list%box(unit)%e%kind == E_SUBMODULE) exit
                unit = site%p%list%box(unit)%e%parent
            end do
            if (unit /= id .and. all(ids /= shown)) call push_int(ids, shown)
        end do
    end associate
    call sort_ids(site, ids)
end subroutine implemented_here

!> The text of a finished page, ending in one line break.
subroutine finish_page(b, text)
    type(buffer_t), intent(inout) :: b                  !! the page
    character(len=:), allocatable, intent(out) :: text  !! the text
    character(len=:), allocatable :: whole
    integer :: last

    call take(b, whole)
    last = verify(whole, ' '//NL, back=.true.)
    text = whole(:last)//NL
end subroutine finish_page

!> Write the cell for what the entries of list `which` say about entity `id`, besides their name.
subroutine list_columns(site, which, id, b)
    type(site_t), intent(in) :: site        !! the site
    integer, intent(in) :: which            !! the list
    integer, intent(in) :: id               !! the entity
    type(buffer_t), intent(inout) :: b      !! the table
    type(buffer_t) :: cell

    associate (e => site%p%list%box(id)%e)
        select case (which)
        case (LIST_MODULES, LIST_PROGRAMS, LIST_BLOCKDATA)
            call location(e%file)
        case (LIST_PROCEDURES)
            call location(e%parent)
            if (e%iface /= IFACE_NONE .or. e%kind == E_INTERFACE) then
                call add_cell('`interface`', b)
            else if (e%kind == E_FUNCTION) then
                call add_cell('`function`', b)
            else if (e%kind == E_SUBROUTINE) then
                call add_cell('`subroutine`', b)
            else
                call add_cell('`procedure`', b)
            end if
        case (LIST_ABSINT, LIST_NAMELISTS)
            call location(e%parent)
        case (LIST_TYPES)
            call location(e%parent)
            if (allocated(e%more%extends)) call link_to(site, e%extends_id, e%more%extends, cell)
            call add_buffer_cell(cell, b)
        end select
    end associate

contains

    !> Write a column linking to entity `where`.
    subroutine location(where)
        integer, intent(in) :: where    !! the entity

        if (where > 0) call link_to(site, where, display_name(site%p%list%box(where)%e), cell)
        call add_buffer_cell(cell, b)
    end subroutine location

end subroutine list_columns

!> Render a list page.
subroutine list_page(site, which, text)
    type(site_t), intent(in) :: site                    !! the site
    integer, intent(in) :: which                        !! the list
    character(len=:), allocatable, intent(out) :: text  !! the page
    type(buffer_t) :: b, cell
    integer :: k

    call front_matter(trim(LIST_TITLE(which)), trim(LIST_TITLE(which)), 'list', '', '', '', b)
    select case (which)
    case (LIST_MODULES, LIST_PROGRAMS, LIST_BLOCKDATA)
        call table_head(trim(LIST_NOUN(which))//' | Source File | Description', b)
    case (LIST_PROCEDURES)
        call table_head(trim(LIST_NOUN(which))//' | Location | Type | Description', b)
    case (LIST_ABSINT, LIST_NAMELISTS)
        call table_head(trim(LIST_NOUN(which))//' | Location | Description', b)
    case (LIST_TYPES)
        call table_head(trim(LIST_NOUN(which))//' | Location | Extends | Description', b)
    case default
        call table_head(trim(LIST_NOUN(which))//' | Description', b)
    end select
    do k = 1, size(site%members(which)%ids)
        associate (id => site%members(which)%ids(k))
            call add(b, '|')
            call link_to(site, id, display_name(site%p%list%box(id)%e), cell)
            call add_buffer_cell(cell, b)
            call list_columns(site, which, id, b)
            if (allocated(site%p%list%box(id)%e%summary)) then
                call add_cell(site%p%list%box(id)%e%summary, b)
            else
                call add(b, '  |')
            end if
            call add(b, NL)
        end associate
    end do
    call finish_page(b, text)
end subroutine list_page

!> Write a line with a link to `url`, if it is set.
subroutine link_line(url, label, b)
    character(len=:), allocatable, intent(in) :: url    !! the link
    character(len=*), intent(in) :: label               !! what it is
    type(buffer_t), intent(inout) :: b                  !! the Markdown

    if (allocated(url)) call add(b, '- ['//label//']('//url//')'//NL)
end subroutine link_line

!> Render the front page.
subroutine index_page(site, front, text)
    type(site_t), intent(in) :: site                    !! the site
    character(len=*), intent(in) :: front               !! the project file's text
    character(len=:), allocatable, intent(out) :: text  !! the page
    type(buffer_t) :: b, links
    character(len=:), allocatable :: name
    integer :: k, up, depth

    associate (s => site%s)
        name = ''
        if (allocated(s%summary)) name = s%summary
        call front_matter(s%project, s%project, 'index', name, '', '', b)
        call logo_name(s, name)
        if (len(name) > 0) call add(b, '![]('//name//')'//NL//NL)
        if (allocated(s%summary)) call add(b, s%summary//NL//NL)
        if (allocated(s%author)) call add(b, 'By '//s%author//NL//NL)
        call link_line(s%project_github, 'Source on GitHub', links)
        call link_line(s%project_gitlab, 'Source on GitLab', links)
        call link_line(s%project_bitbucket, 'Source on Bitbucket', links)
        call link_line(s%project_sourceforge, 'Source on SourceForge', links)
        call link_line(s%project_website, 'Project website', links)
        call link_line(s%project_download, 'Download', links)
        call take(links, name)
        if (len(name) > 0) call add(b, name//NL)
        do k = 1, NUM_LISTS
            if (size(site%members(k)%ids) == 0) cycle
            call add(b, '- ['//trim(LIST_TITLE(k))//'](lists/'//trim(LIST_FILE(k))//'.md) ('// &
                     trim(int_text(size(site%members(k)%ids)))//')'//NL)
        end do
        call add(b, NL)
        if (size(site%pages) > 0) then
            call add_heading('Pages', b)
            do k = 1, size(site%pages)
                depth = 0
                up = site%pages(k)%parent
                do while (up > 0)
                    depth = depth + 1
                    up = site%pages(up)%parent
                end do
                call add(b, repeat('  ', depth)//'- ['//site%pages(k)%title//'](page/'// &
                         site%pages(k)%path(:len(site%pages(k)%path) - 5)//'.md)'//NL)
            end do
            call add(b, NL)
        end if
        call add(b, front)
    end associate
    call finish_page(b, text)
end subroutine index_page

!> Render static page `k`.
subroutine static_page(site, k, text)
    type(site_t), intent(in) :: site                    !! the site
    integer, intent(in) :: k                            !! the page
    character(len=:), allocatable, intent(out) :: text  !! the page
    type(buffer_t) :: b

    associate (page => site%pages(k))
        call front_matter(page%title, page%title, 'page', '', '', '', b)
        if (allocated(page%author)) call add(b, '- **author:** '//page%author//NL)
        if (allocated(page%date)) call add(b, '- **date:** '//page%date//NL)
        if (allocated(page%author) .or. allocated(page%date)) call add(b, NL)
        call add(b, page%html)
    end associate
    call finish_page(b, text)
end subroutine static_page

!> Render the page of entity `id` and write it.
subroutine write_entity_page(site, id, directory, stat)
    type(site_t), intent(in) :: site            !! the site
    integer, intent(in) :: id                   !! the entity
    character(len=*), intent(in) :: directory   !! the output directory
    integer, intent(out) :: stat                !! nonzero on failure
    character(len=:), allocatable :: text, url, errmsg

    call entity_page(site, id, text)
    call entity_url(site%p%list, id, url)
    call write_whole_file(directory//'/'//url(:len(url) - 5)//'.md', text, stat, errmsg)
end subroutine write_entity_page

!> Render the pages of entities `ids` and write them, in parallel.
subroutine write_entity_pages(site, ids, directory, stat, errmsg)
    type(site_t), intent(in) :: site                    !! the site
    integer, intent(in) :: ids(:)                       !! the entities
    character(len=*), intent(in) :: directory           !! the output directory
    integer, intent(out) :: stat                        !! nonzero on failure
    character(len=:), allocatable, intent(out) :: errmsg !! what is wrong
    integer, allocatable :: results(:)
    integer :: k

    allocate (results(size(ids)))
    call progress_start('Rendering pages', size(ids))
    !$omp parallel do schedule(dynamic) num_threads(max(1, site%s%parallel)) default(shared) private(k)
    do k = 1, size(ids)
        call write_entity_page(site, ids(k), directory, results(k))
        call progress_tick()
    end do
    !$omp end parallel do
    call progress_finish()
    stat = 0
    do k = 1, size(ids)
        if (results(k) == 0) cycle
        stat = results(k)
        errmsg = 'could not write the page of '//site%p%list%box(ids(k))%e%name
        return
    end do
end subroutine write_entity_pages

!> Run formatter `command` on the Markdown files in `directory`, if there is one. The files are complete
!> without it, so a formatter that is missing or fails only gets a warning.
subroutine format_pages(command, directory)
    character(len=*), intent(in) :: command     !! the command, or empty for none
    character(len=*), intent(in) :: directory   !! the output directory
    integer :: stat
    character(len=16) :: status_text

    if (len_trim(command) == 0) return
    call run_command(command//' '//quoted_path(directory), stat)
    if (stat == 0) return
    write (status_text, '(i0)') stat
    call warn('the Markdown files are not formatted: "'//command//'" failed with status '//trim(status_text))
end subroutine format_pages

!> Create the directories that the pages of entities `ids` are in: one for each module and submodule,
!> and those of kinds, such as `proc`, that have pages.
subroutine entity_directories(site, ids, directory, stat, errmsg)
    type(site_t), intent(in) :: site                    !! the site
    integer, intent(in) :: ids(:)                       !! the entities with a page
    character(len=*), intent(in) :: directory           !! the output directory
    integer, intent(out) :: stat                        !! nonzero on failure
    character(len=:), allocatable, intent(out) :: errmsg !! what is wrong
    type(name_index_t) :: made
    character(len=:), allocatable :: url
    integer :: k, at

    stat = 0
    do k = 1, size(ids)
        call entity_url(site%p%list, ids(k), url)
        at = index(url, '/', back=.true.)
        if (at <= 1) cycle
        if (index_find(made, url(:at - 1)) > 0) cycle
        call index_set(made, url(:at - 1), 1)
        call make_directory(directory//'/'//url(:at - 1), stat)
        if (stat /= 0) then
            errmsg = 'could not create '//directory//'/'//url(:at - 1)
            return
        end if
    end do
end subroutine entity_directories

!> Write the documentation as Markdown files.
subroutine write_markdown_site(p, s, front, pages_in, count, stat, errmsg)
    type(project_t), intent(inout), target :: p         !! the project
    type(settings_t), intent(in), target :: s           !! the settings
    character(len=*), intent(in) :: front               !! the project file's text
    type(page_t), intent(in), target :: pages_in(:)     !! the static pages
    integer, intent(out) :: count                       !! how many pages were written
    integer, intent(out) :: stat                        !! nonzero on failure
    character(len=:), allocatable, intent(out) :: errmsg !! what is wrong
    type(site_t) :: site
    integer, allocatable :: ids(:)
    character(len=:), allocatable :: text, directory
    integer :: k

    call prepare_site(site, p, s, pages_in)
    allocate (ids(0))
    do k = 1, p%list%n
        if (has_page(site, k)) call push_int(ids, k)
    end do

    directory = s%output_dir
    call make_directory(directory, stat)
    if (stat == 0) call make_directory(directory//'/lists', stat)
    if (stat == 0 .and. size(pages_in) > 0) call make_directory(directory//'/page', stat)
    if (stat /= 0) then
        errmsg = 'could not create '//directory
        return
    end if
    call entity_directories(site, ids, directory, stat, errmsg)
    if (stat /= 0) return
    call page_directories(directory, pages_in)

    call write_entity_pages(site, ids, directory, stat, errmsg)
    if (stat /= 0) return
    count = size(ids)

    do k = 1, NUM_LISTS
        if (size(site%members(k)%ids) == 0) cycle
        call list_page(site, k, text)
        call write_whole_file(directory//'/lists/'//trim(LIST_FILE(k))//'.md', text, stat, errmsg)
        if (stat /= 0) return
        count = count + 1
    end do
    do k = 1, size(pages_in)
        call static_page(site, k, text)
        call write_whole_file(directory//'/page/'//pages_in(k)%path(:len(pages_in(k)%path) - 5)//'.md', text, stat, errmsg)
        if (stat /= 0) return
        count = count + 1
    end do
    call index_page(site, front, text)
    call write_whole_file(directory//'/index.md', text, stat, errmsg)
    if (stat /= 0) return
    count = count + 1
    ! Before the project's own files arrive, as they are not the formatter's to change
    call format_pages(s%markdown_formatter, directory)
    call copy_project_files(s, directory, pages_in)
end subroutine write_markdown_site

end module fdoc_site_markdown
