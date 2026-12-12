module test_site
!! The pages of a small project on real files, through the whole program.
use testdrive, only: new_unittest, unittest_type, error_type, check
use test_run, only: run_fdoc
use fdoc_util, only: string_t, read_whole_file, write_whole_file
use fdoc_shell, only: make_directory, remove_directory
use ffmt_fs, only: is_directory
implicit none
private

public :: collect_site

! each test has its own directory, as tests run in parallel
character(len=*), parameter :: WITH_LOGO = 'build/test site logo'
character(len=*), parameter :: NO_LOGO = 'build/test site no logo'
character(len=*), parameter :: NL = new_line('a')

contains

!> The tests of this module.
subroutine collect_site(testsuite)
    type(unittest_type), allocatable, intent(out) :: testsuite(:)   !! the tests

    testsuite = [new_unittest("logo", test_logo), new_unittest("logo that is missing", test_missing_logo), &
                 new_unittest("external project", test_external), &
                 new_unittest("where a type is used", test_type_uses), &
                 new_unittest("command line before the checks", test_late_options), &
                 new_unittest("Markdown output", test_markdown_output), &
                 new_unittest("Markdown formatter", test_markdown_formatter), &
                 new_unittest("private procedures bound to a public type", test_bound_private), &
                 new_unittest("separate procedure in one module", test_separate_in_module), &
                 new_unittest("a directory for each module", test_module_directories)]
end subroutine collect_site

!> Write a project with the setting `logo: small.svg` in `root`, and run fdoc on it.
subroutine make_site(root, error)
    character(len=*), intent(in) :: root                    !! the directory
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=:), allocatable :: errmsg
    integer :: stat

    call remove_directory(root)
    call make_directory(root//'/src', stat)
    call write_whole_file(root//'/ford.md', 'project: logos'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          'logo: small.svg'//NL//NL//'The project.'//NL, stat, errmsg)
    call check(error, stat, 0, 'the project file')
    if (allocated(error)) return
    call write_whole_file(root//'/src/a.f90', 'module m'//NL//'end module m'//NL, stat, errmsg)
    call check(error, stat, 0, 'the source')
end subroutine make_site

!> Checks: Markdown output writes a page for a module, with links to Markdown files and no HTML.
subroutine test_markdown_output(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site markdown'
    type(string_t) :: args(4)
    character(len=:), allocatable :: text, errmsg
    logical :: exists
    integer :: first, stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: md'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          'md_extensions: markdown.extensions.toc'//NL//NL//'See [[m]].'//NL, stat, errmsg)
    call check(error, stat, 0, 'the project file')
    if (allocated(error)) return
    call write_whole_file(ROOT//'/src/a.f90', 'module g'//NL//'integer :: i, j'//NL//'end module g'//NL// &
                          'module m'//NL// &
                          '!! Uses \(x\) and [[f]].'//NL//'!!'//NL// &
                          '!! ## `a_b` - c'//NL//'!!'//NL//'!! ### Given {#mine}'//NL//'!!'//NL// &
                          '!! A [link](other.html#'//NL//'!! part) here.'//NL// &
                          'use g, only: i'//NL//'use G, only: j'//NL//'use iso_c_binding'//NL//'contains'//NL// &
                          '!> Say "hi" \ to `a`.'//NL// &
                          'function f(a)'//NL//'integer :: a, f !! the a|b'//NL//'end function f'//NL// &
                          'end module m'//NL, stat, errmsg)
    call check(error, stat, 0, 'the source')
    if (allocated(error)) return
    args(1)%s = '-q'
    args(2)%s = '--markdown_formatter'
    args(3)%s = ''
    args(4)%s = ROOT//'/ford.md'
    call check(error, run_fdoc(args), 0, 'the run')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the front page')
    if (allocated(error)) return
    call check(error, index(text, '[`m`](m/_index.md)') > 0, 'a link on the front page')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/_index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the module')
    if (allocated(error)) return
    first = index(text, '- [`g`](../g/_index.md)')
    call check(error, first > 0, 'a used module')
    if (allocated(error)) return
    call check(error, index(text(first + 1:), '- [`g`]') == 0, 'a module used twice is listed once')
    if (allocated(error)) return
    call check(error, index(text, '`iso_c_binding`') > 0, 'the next used module')
    if (allocated(error)) return
    call check(error, index(text, 'Uses $x$ and [`f`](../m/f.md).') > 0, 'math and a link in documentation')
    if (allocated(error)) return
    call check(error, index(text, '## <a id="a_b-c"></a>`a_b` - c') > 0, 'the id of a heading')
    if (allocated(error)) return
    call check(error, index(text, '### <a id="mine"></a>Given'//NL) > 0, 'an id given to a heading')
    if (allocated(error)) return
    call check(error, index(text, '[link](other.md#part)') > 0, 'a link over two lines')
    if (allocated(error)) return
    call check(error, index(text, '---'//NL//'title: "module m"'//NL//'linkTitle: "m"'//NL// &
                            'description: "Uses $x$ and f."'//NL//'params:'//NL//'  kind: "module"'//NL//'---'//NL) == 1, &
               'front matter, with the summary as plain text')
    if (allocated(error)) return
    call check(error, index(text, '# module') == 0, 'no title heading')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/f.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the procedure')
    if (allocated(error)) return
    call check(error, index(text, 'description: "Say \"hi\" \\ to a."'//NL) > 0, 'quotes and backslashes escaped')
    if (allocated(error)) return
    call check(error, index(text, '  kind: "function"'//NL//'  unit: "m"'//NL//'  unit_page: "m/_index"'//NL//'---') > 0, &
               'the unit of a procedure')
    if (allocated(error)) return
    call check(error, index(text, 'the a\|b') > 0, 'a bar in a table')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/index.html', exist=exists)
    call check(error, .not. exists, 'no HTML')
end subroutine test_markdown_output

!> Checks: the formatter runs on the output directory before the project's files are copied, and one that
!> fails leaves the pages as they were written.
subroutine test_markdown_formatter(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site formatter'
    character(len=*), parameter :: MARK = "sh -c 'test ! -e ""$0/media/a.md"" && echo done > ""$0/formatted""'"
    type(string_t) :: args(4)
    character(len=:), allocatable :: errmsg
    character(len=16) :: system
    logical :: exists
    integer :: stat

    call get_environment_variable('OS', system)
    if (system == 'Windows_NT') return
    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call make_directory(ROOT//'/media', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: md'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          'media_dir: ./media'//NL//NL//'The project.'//NL, stat, errmsg)
    call check(error, stat, 0, 'the project file')
    if (allocated(error)) return
    call write_whole_file(ROOT//'/media/a.md', '# a'//NL, stat, errmsg)
    call check(error, stat, 0, 'the media file')
    if (allocated(error)) return
    call write_whole_file(ROOT//'/src/a.f90', 'module m'//NL//'end module m'//NL, stat, errmsg)
    call check(error, stat, 0, 'the source')
    if (allocated(error)) return
    args(1)%s = '-q'
    args(2)%s = '--markdown_formatter'
    args(3)%s = MARK
    args(4)%s = ROOT//'/ford.md'
    call check(error, run_fdoc(args), 0, 'the run')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/formatted', exist=exists)
    call check(error, exists, 'the formatter ran on the output, before the media were copied')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/media/a.md', exist=exists)
    call check(error, exists, 'the media were copied')
    if (allocated(error)) return

    args(3)%s = 'exit 3 ;'
    call check(error, run_fdoc(args), 0, 'the run with a formatter that fails')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/m/_index.md', exist=exists)
    call check(error, exists, 'the pages are kept')
end subroutine test_markdown_formatter

!> Run fdoc on the project in `root`, without a formatter, so that the checks see the Markdown fdoc writes.
subroutine run_site(root, error)
    character(len=*), intent(in) :: root                    !! the directory
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    type(string_t) :: args(4)

    args(1)%s = '-q'
    args(2)%s = '--markdown_formatter'
    args(3)%s = ''
    args(4)%s = root//'/ford.md'
    call check(error, run_fdoc(args), 0, 'the run')
end subroutine run_site

!> Checks: the logo goes in the site, and on the main page.
subroutine test_logo(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=:), allocatable :: text, errmsg
    logical :: copied
    integer :: stat

    call make_site(WITH_LOGO, error)
    if (allocated(error)) return
    call write_whole_file(WITH_LOGO//'/small.svg', '<svg xmlns="http://www.w3.org/2000/svg"/>', stat, errmsg)
    call run_site(WITH_LOGO, error)
    if (allocated(error)) return
    inquire (file=WITH_LOGO//'/doc/logo.svg', exist=copied)
    call check(error, copied, 'it is copied, keeping its extension')
    if (allocated(error)) return
    call read_whole_file(WITH_LOGO//'/doc/index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the main page')
    if (allocated(error)) return
    call check(error, index(text, '---'//NL//NL//'![](logo.svg)'//NL) > 0, 'it is on the page, first after the front matter')
    call remove_directory(WITH_LOGO)
end subroutine test_logo

!> Checks: a logo that is not there does not stop the run, or leave a broken image.
subroutine test_missing_logo(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=:), allocatable :: text, errmsg
    integer :: stat

    call make_site(NO_LOGO, error)
    if (allocated(error)) return
    call run_site(NO_LOGO, error)
    if (allocated(error)) return
    call read_whole_file(NO_LOGO//'/doc/index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the main page')
    if (allocated(error)) return
    call check(error, index(text, '![](') == 0, 'there is no image')
    call remove_directory(NO_LOGO)
end subroutine test_missing_logo

!> Checks: an external project is not read, and does not stop the run; its module is named without a link.
subroutine test_external(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site external'
    character(len=:), allocatable :: text, errmsg
    integer :: stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call make_directory(ROOT//'/other', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: uses'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          'external: other=./other'//NL//NL//'The project.'//NL, stat, errmsg)
    call check(error, stat, 0, 'the project file')
    if (allocated(error)) return
    call write_whole_file(ROOT//'/src/a.f90', 'module m'//NL//'use lib'//NL//'end module m'//NL, stat, errmsg)
    call write_whole_file(ROOT//'/other/modules.json', '{"modules": [{"name": "lib", "obj": "module", '// &
                          '"external_url": "./module/lib.html", "pub_vars": [{"name": "a", "obj": "variable"}, '// &
                          '{"name": "b", "obj": "variable"}]}]}', stat, errmsg)
    call check(error, stat, 0, 'the external project')
    if (allocated(error)) return
    call run_site(ROOT, error)
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/_index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the module')
    if (allocated(error)) return
    call check(error, index(text, '- `lib`'//NL) > 0, 'the module of the external project, without a link')
    call remove_directory(ROOT)
end subroutine test_external

!> Checks: the uses of a type, without its own methods, its own components or local variables, and with
!> a private specific procedure shown as its generic.
subroutine test_type_uses(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site uses'
    character(len=:), allocatable :: text, errmsg
    integer :: stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: uses'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          NL//'The project.'//NL, stat, errmsg)
    call write_whole_file(ROOT//'/src/a.f90', &
                          'module m'//NL//'private'//NL//'public :: thing, holder, shared, takes, gives, plain, generic'//NL// &
                          'type :: thing'//NL//'type(thing), pointer :: next => null()'//NL//'contains'//NL// &
                          'procedure :: method'//NL//'end type thing'//NL// &
                          'type :: holder'//NL//'type(thing) :: part'//NL//'end type holder'//NL// &
                          'type(thing) :: shared'//NL// &
                          'interface generic'//NL//'module procedure hidden'//NL//'end interface generic'//NL// &
                          'contains'//NL// &
                          'subroutine method(self)'//NL//'class(thing) :: self'//NL//'end subroutine method'//NL// &
                          'subroutine takes(x)'//NL//'type(thing) :: x'//NL//'end subroutine takes'//NL// &
                          'function gives() result(r)'//NL//'type(thing) :: r'//NL//'end function gives'//NL// &
                          'subroutine plain()'//NL//'type(thing) :: local'//NL//'end subroutine plain'//NL// &
                          'subroutine hidden(y)'//NL//'type(thing) :: y'//NL//'end subroutine hidden'//NL// &
                          'end module m'//NL, stat, errmsg)
    call check(error, stat, 0, 'the source')
    if (allocated(error)) return
    call run_site(ROOT, error)
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/thing.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the type')
    if (allocated(error)) return
    call check(error, index(text, '## Where it is used') > 0, 'the section')
    if (allocated(error)) return
    text = text(index(text, '## Where it is used'):)
    call check(error, index(text, '### Argument of (2)') > 0, 'a procedure, and a generic in place of a specific')
    if (allocated(error)) return
    call check(error, index(text, '[`takes`](../m/takes.md)') > 0, 'an argument')
    if (allocated(error)) return
    call check(error, index(text, '[`generic`](../m/generic.md)') > 0, 'the generic of a private procedure')
    if (allocated(error)) return
    call check(error, index(text, '### Returned by (1)') > 0 .and. index(text, '[`gives`]') > 0, 'a result')
    if (allocated(error)) return
    call check(error, index(text, '### Component of (1)') > 0 .and. index(text, '[`holder`]') > 0, 'a component')
    if (allocated(error)) return
    call check(error, index(text, '[`shared`](../m/_index.md#variable-shared)') > 0, 'a module variable')
    if (allocated(error)) return
    call check(error, index(text, 'method') == 0, 'not its own method')
    if (allocated(error)) return
    call check(error, index(text, '`plain`') == 0, 'not a local variable')
    if (allocated(error)) return
    call check(error, index(text, '`thing`') == 0, 'not a component of itself')
    call remove_directory(ROOT)
end subroutine test_type_uses

!> Checks: options from the command line count as much as those of the project file. An extension given
!> with `-e` must reach the list of files to read, which is made by the checks.
subroutine test_late_options(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site late'
    character(len=:), allocatable :: errmsg
    type(string_t) :: args(4)
    logical :: found
    integer :: stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: late'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          'extensions: f90'//NL//'fpp_extensions: fypp'//NL//NL//'The project.'//NL, stat, errmsg)
    call write_whole_file(ROOT//'/src/upper.F90', 'module upper'//NL//'end module upper'//NL, stat, errmsg)
    call check(error, stat, 0, 'the source')
    if (allocated(error)) return
    args(1)%s = '-q'
    args(2)%s = '-e'
    args(3)%s = 'F90'
    args(4)%s = ROOT//'/ford.md'
    call check(error, run_fdoc(args), 0, 'the run')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/upper/_index.md', exist=found)
    call check(error, found, 'the file of an extension from the command line is read')
    call remove_directory(ROOT)
end subroutine test_late_options

!> Checks: a private procedure that a public type binds to has a page, which the binding links to; a
!> separate module procedure has one page, in the directory of its module, with the summary and arguments of its interface; a
!> private procedure reached only through a generic binding has a page; one that is not bound stays hidden.
subroutine test_bound_private(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site bound'
    character(len=:), allocatable :: text, errmsg
    logical :: found
    integer :: stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: bound'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          'source: true'//NL//NL//'The project.'//NL, stat, errmsg)
    call write_whole_file(ROOT//'/src/m.f90', &
                          'module m'//NL//'private'//NL//'public :: ctx'//NL// &
                          'type :: ctx'//NL//'contains'//NL//'procedure :: geo'//NL// &
                          'procedure, private :: one'//NL//'generic :: both => one'//NL//'end type ctx'//NL// &
                          'interface'//NL//'!> Summary of the interface.'//NL// &
                          'module subroutine geo(self)'//NL//'class(ctx) :: self !! the context'//NL// &
                          'end subroutine geo'//NL// &
                          'end interface'//NL//'contains'//NL// &
                          '!> Only through the generic.'//NL//'subroutine one(self)'//NL//'class(ctx) :: self'//NL// &
                          'end subroutine one'//NL// &
                          'subroutine unbound()'//NL//'end subroutine unbound'//NL//'end module m'//NL, stat, errmsg)
    call check(error, stat, 0, 'the module')
    if (allocated(error)) return
    call write_whole_file(ROOT//'/src/s.f90', &
                          'submodule (m) s'//NL//'contains'//NL//'!> ## Details'//NL//'!>'//NL// &
                          '!> Text of the body.'//NL//'module procedure geo'//NL//'end procedure geo'//NL// &
                          'end submodule s'//NL, stat, errmsg)
    call check(error, stat, 0, 'the submodule')
    if (allocated(error)) return
    call run_site(ROOT, error)
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/s/geo.md', exist=found)
    call check(error, .not. found, 'no page of the body alone, in the submodule')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/geo.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the procedure')
    if (allocated(error)) return
    call check(error, index(text, 'title: "subroutine geo"') > 0, 'called a subroutine')
    if (allocated(error)) return
    call check(error, index(text, 'Summary of the interface.') > 0 .and. index(text, 'the context') > 0, &
               'the summary and the arguments of the interface')
    if (allocated(error)) return
    call check(error, index(text, 'Summary of the interface.') < index(text, '## Arguments'), &
               'the summary, then the arguments')
    if (allocated(error)) return
    call check(error, index(text, 'Text of the body.') > index(text, 'Summary of the interface.') .and. &
               index(text, 'Text of the body.') < index(text, '## Arguments'), 'the documentation of the body')
    if (allocated(error)) return
    call check(error, index(text, '- **Implementation:** submodule [`s`](../s/_index.md) in [`s.f90`](../sourcefile/s.f90.md)') &
               > 0, 'where the body is')
    if (allocated(error)) return
    call check(error, index(text, '### Interface') > 0 .and. index(text, '### Implementation') > 0 .and. &
               index(text, 'module procedure geo') > index(text, '### Implementation'), 'the code of both')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/s/_index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the submodule')
    if (allocated(error)) return
    call check(error, index(text, '[`geo`](../m/geo.md)') > 0, 'the submodule lists the procedure')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/ctx.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the type')
    if (allocated(error)) return
    call check(error, index(text, '[`geo`](../m/geo.md)') > 0, 'the binding links to the procedure')
    if (allocated(error)) return
    call check(error, index(text, '`both` | [`one`](../m/one.md)') > 0, &
               'the generic binding links to the procedure of a binding that is not shown')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/m/one.md', exist=found)
    call check(error, found, 'a procedure reached through a generic binding')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/m/unbound.md', exist=found)
    call check(error, .not. found, 'a private procedure that is not bound')
    call remove_directory(ROOT)
end subroutine test_bound_private

!> Checks: a separate module procedure whose interface and body are in the same module is listed once
!> on the page of the module.
subroutine test_separate_in_module(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site separate'
    character(len=:), allocatable :: text, errmsg
    integer :: stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: separate'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          NL//'The project.'//NL, stat, errmsg)
    call write_whole_file(ROOT//'/src/m.f90', &
                          'module m'//NL//'interface'//NL//'!> The interface.'//NL//'module subroutine geo()'//NL// &
                          'end subroutine geo'//NL//'end interface'//NL//'contains'//NL//'!> The body.'//NL// &
                          'module procedure geo'//NL//'end procedure geo'//NL//'end module m'//NL, stat, errmsg)
    call check(error, stat, 0, 'the module')
    if (allocated(error)) return
    call run_site(ROOT, error)
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/_index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the module')
    if (allocated(error)) return
    call check(error, index(text, '[`geo`]') > 0 .and. index(text, '[`geo`]', back=.true.) == index(text, '[`geo`]'), &
               'listed once')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/m/geo.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the procedure')
    if (allocated(error)) return
    call check(error, index(text, 'The interface.') > 0 .and. index(text, 'The body.') > 0, 'the documentation of both')
    call remove_directory(ROOT)
end subroutine test_separate_in_module

!> Checks: each module has a directory with its page as `_index.md` and the pages of what it holds; a
!> generic and a specific procedure of the same name in one module get `name` and `name~2`; a module
!> named like a directory of the output gets `name~2`; a procedure outside any module stays in `proc`;
!> directories without pages, such as `type`, are not made.
subroutine test_module_directories(error)
    type(error_type), allocatable, intent(out) :: error     !! the failure, if any
    character(len=*), parameter :: ROOT = 'build/test site directories'
    character(len=:), allocatable :: text, errmsg
    logical :: found
    integer :: stat

    call remove_directory(ROOT)
    call make_directory(ROOT//'/src', stat)
    call write_whole_file(ROOT//'/ford.md', 'project: directories'//NL//'src_dir: ./src'//NL//'output_dir: ./doc'//NL// &
                          NL//'The project.'//NL, stat, errmsg)
    call write_whole_file(ROOT//'/src/a.f90', &
                          'module Shapes'//NL//'type :: Box'//NL//'end type Box'//NL// &
                          'abstract interface'//NL//'subroutine visit()'//NL//'end subroutine visit'//NL// &
                          'end interface'//NL//'interface area'//NL//'module procedure area'//NL//'end interface area'//NL// &
                          'contains'//NL//'subroutine area(b)'//NL//'type(Box) :: b'//NL//'end subroutine area'//NL// &
                          'end module Shapes'//NL// &
                          'module lists'//NL//'contains'//NL//'subroutine walk()'//NL//'end subroutine walk'//NL// &
                          'end module lists'//NL// &
                          'subroutine outside()'//NL//'end subroutine outside'//NL, stat, errmsg)
    call check(error, stat, 0, 'the source')
    if (allocated(error)) return
    call run_site(ROOT, error)
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/shapes/_index.md', text, stat, errmsg)
    call check(error, stat, 0, 'the page of the module, in its lowercase directory')
    if (allocated(error)) return
    call check(error, index(text, '[`Box`](../shapes/box.md)') > 0, 'a link to the type')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/shapes/box.md', exist=found)
    call check(error, found, 'the type')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/shapes/visit.md', exist=found)
    call check(error, found, 'the abstract interface')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/shapes/area.md', exist=found)
    call check(error, found, 'the generic interface')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/shapes/area~2.md', exist=found)
    call check(error, found, 'the procedure of the same name')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/lists~2/walk.md', exist=found)
    call check(error, found, 'a module named like a directory of the output')
    if (allocated(error)) return
    inquire (file=ROOT//'/doc/lists/modules.md', exist=found)
    call check(error, found, 'the list of modules is still in lists')
    if (allocated(error)) return
    call read_whole_file(ROOT//'/doc/proc/outside.md', text, stat, errmsg)
    call check(error, stat, 0, 'a procedure outside any module')
    if (allocated(error)) return
    call check(error, index(text, 'unit:') == 0, 'with no unit')
    if (allocated(error)) return
    call check(error, .not. is_directory(ROOT//'/doc/type') .and. .not. is_directory(ROOT//'/doc/interface'), &
               'no directory without pages')
    call remove_directory(ROOT)
end subroutine test_module_directories

end module test_site
