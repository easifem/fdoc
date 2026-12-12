module test_project_file
!! Project file metadata, which must split exactly as FORD splits it.
use testdrive, only: new_unittest, unittest_type, error_type, check
use fdoc_project_file, only: parse_metadata, metadata_t, load_project
use fdoc_settings, only: settings_t, dump_settings
use fdoc_shell, only: make_directory
use fdoc_util, only: join, write_whole_file
implicit none
private

public :: collect_project_file

character, parameter :: NL = achar(10)

contains

!> The tests of this module.
subroutine collect_project_file(testsuite)
    type(unittest_type), allocatable, intent(out) :: testsuite(:)   !! the tests
    testsuite = [ &
                new_unittest("plain metadata", test_plain), &
                new_unittest("yaml fences", test_fences), &
                new_unittest("continuation lines", test_continuation), &
                new_unittest("repeated keys", test_repeated), &
                new_unittest("empty values", test_empty_value), &
                new_unittest("no metadata", test_no_metadata), &
                new_unittest("keys are lowercased", test_case), &
                new_unittest("a TOML file is not a project file", test_toml_refused), &
                new_unittest("settings written as a project file", test_dump_round_trip) &
                ]
end subroutine collect_project_file

!> Checks: plain metadata.
subroutine test_plain(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('project: x'//NL//'author: a b'//NL//NL//'Body'//NL//'more', m)
    call check(error, size(m%items), 2)
    if (allocated(error)) return
    call check(error, m%items(2)%key, 'author')
    if (allocated(error)) return
    call check(error, m%items(2)%values(1)%s, 'a b')
    if (allocated(error)) return
    call check(error, join(m%body, NL), 'Body'//NL//'more')
end subroutine test_plain

!> Checks: yaml fences.
subroutine test_fences(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('---'//NL//'project: x'//NL//'---'//NL//'Body', m)
    call check(error, size(m%items), 1)
    if (allocated(error)) return
    call check(error, join(m%body, NL), 'Body')
end subroutine test_fences

!> Checks: continuation lines.
subroutine test_continuation(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('display: public'//NL//'         private'//NL//'    protected'//NL, m)
    call check(error, size(m%items(1)%values), 3)
    if (allocated(error)) return
    call check(error, m%items(1)%values(3)%s, 'protected')
end subroutine test_continuation

!> Checks: repeated keys.
subroutine test_repeated(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('src_dir: a'//NL//'project: x'//NL//'src_dir: b'//NL, m)
    call check(error, size(m%items), 2)
    if (allocated(error)) return
    call check(error, size(m%items(1)%values), 2)
    if (allocated(error)) return
    call check(error, m%items(1)%values(2)%s, 'b')
end subroutine test_repeated

!> Checks: empty values.
subroutine test_empty_value(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('docmark_alt:'//NL//'docmark: !'//NL, m)
    call check(error, m%items(1)%values(1)%s, '')
    if (allocated(error)) return
    call check(error, m%items(2)%values(1)%s, '!')
end subroutine test_empty_value

!> Checks: no metadata.
subroutine test_no_metadata(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('Just text, not a key'//NL//'second line', m)
    call check(error, size(m%items), 0)
    if (allocated(error)) return
    call check(error, join(m%body, NL), 'Just text, not a key'//NL//'second line')
end subroutine test_no_metadata

!> Checks: keys are lowercased.
subroutine test_case(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(metadata_t) :: m
    call parse_metadata('Project: Mixed Value'//NL, m)
    call check(error, m%items(1)%key, 'project')
    if (allocated(error)) return
    call check(error, m%items(1)%values(1)%s, 'Mixed Value')
end subroutine test_case

!> Checks: settings are not read from TOML, so `fpm.toml` given as the project file is an error.
subroutine test_toml_refused(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    character(len=*), parameter :: DIRECTORY = 'build/test_project_file'
    type(settings_t) :: s
    character(len=:), allocatable :: body, msg
    integer :: stat

    call make_directory(DIRECTORY, stat)
    call write_whole_file(DIRECTORY//'/fpm.toml', 'name = "x"'//NL//'[extra.ford]'//NL//'project = "Mine"'//NL, stat, msg)
    call check(error, stat, 0)
    if (allocated(error)) return
    call load_project(DIRECTORY//'/fpm.toml', DIRECTORY, s, body, stat, msg)
    call check(error, stat /= 0, 'an error')
    if (allocated(error)) return
    call check(error, index(msg, 'not read from TOML') > 0, 'that says why')
    if (allocated(error)) return
    call load_project('', DIRECTORY, s, body, stat, msg)
    call check(error, stat /= 0 .and. index(msg, 'ford.md') > 0, 'no ford.md, and fpm.toml is not read in its place')
end subroutine test_toml_refused

!> Checks: the settings that `--dump-settings` prints are a project file that gives the same settings, with
!> lists and maps on continuation lines, and without the options that fdoc ignores.
subroutine test_dump_round_trip(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    character(len=*), parameter :: DIRECTORY = 'build/test_project_file_dump'
    type(settings_t) :: s
    character(len=:), allocatable :: body, msg, first, second
    integer :: stat

    call make_directory(DIRECTORY, stat)
    call write_whole_file(DIRECTORY//'/ford.md', 'project: Mine'//NL//'summary: One line,'//NL//'    and the next.'//NL// &
                          'src_dir: ./a'//NL//'    ./b'//NL// &
                          'source: true'//NL//'parallel: 3'//NL//'graph: true'//NL// &
                          'alias: one = https://one.org'//NL//'    two = https://two.org'//NL// &
                          'extra_mods: tomlf: https://toml-f.github.io'//NL// &
                          'extra_filetypes: inc ! fortran'//NL//NL//'Body'//NL, stat, msg)
    call check(error, stat, 0)
    if (allocated(error)) return
    call load_project(DIRECTORY//'/ford.md', DIRECTORY, s, body, stat, msg)
    call check(error, stat, 0, 'the first project file')
    if (allocated(error)) return
    first = dump_settings(s)
    call check(error, index(first, 'summary: One line,'//NL//'    and the next.'//NL) > 0, 'a text of two lines')
    if (allocated(error)) return
    call check(error, index(first, 'src_dir: ./a'//NL//'    ./b'//NL) > 0, 'a list')
    if (allocated(error)) return
    call check(error, index(first, 'alias: one = https://one.org'//NL//'    two = https://two.org'//NL) > 0, 'a map')
    if (allocated(error)) return
    call check(error, index(first, 'extra_mods: tomlf: https://toml-f.github.io'//NL) > 0, 'a module elsewhere')
    if (allocated(error)) return
    call check(error, index(first, 'source: true'//NL) > 0 .and. index(first, 'parallel: 3'//NL) > 0, &
               'a logical and a number')
    if (allocated(error)) return
    call check(error, index(first, 'graph') == 0 .and. index(first, 'extra_filetypes') == 0, 'not the options fdoc ignores')
    if (allocated(error)) return

    call write_whole_file(DIRECTORY//'/again.md', first//NL//'Body'//NL, stat, msg)
    call load_project(DIRECTORY//'/again.md', DIRECTORY, s, body, stat, msg)
    call check(error, stat, 0, 'the printed settings as a project file')
    if (allocated(error)) return
    second = dump_settings(s)
    call check(error, second == first, 'the same settings')
end subroutine test_dump_round_trip

end module test_project_file
