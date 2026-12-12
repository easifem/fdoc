module test_markdown
!! The Markdown of doc comments, made ready for a Markdown site: what fdoc replaces, and what it leaves
!! for the site generator.
use testdrive, only: new_unittest, unittest_type, error_type, check
use fdoc_markdown, only: markdown_to_markdown, markdown_options_t
use fdoc_settings, only: map_entry_t
implicit none
private

public :: collect_markdown

character, parameter :: NL = achar(10)

contains

!> The tests of this module.
subroutine collect_markdown(testsuite)
    type(unittest_type), allocatable, intent(out) :: testsuite(:)   !! the tests
    testsuite = [ &
                new_unittest("plain Markdown is left as it is", test_plain), &
                new_unittest("aliases", test_aliases), &
                new_unittest("admonitions", test_admonitions), &
                new_unittest("math", test_math), &
                new_unittest("ids of headings", test_heading_ids), &
                new_unittest("links between pages", test_links), &
                new_unittest("fenced code is left as it is", test_fenced) &
                ]
end subroutine collect_markdown

!> Check that `source` converts to `expected`.
subroutine expect(error, source, expected, options)
    type(error_type), allocatable, intent(out) :: error         !! the failure, if any
    character(len=*), intent(in) :: source                      !! the Markdown
    character(len=*), intent(in) :: expected                    !! the result
    type(markdown_options_t), intent(in), optional :: options   !! the options
    type(markdown_options_t) :: defaults
    character(len=:), allocatable :: markdown

    if (present(options)) then
        call markdown_to_markdown(source, options, markdown)
    else
        call markdown_to_markdown(source, defaults, markdown)
    end if
    call check(error, markdown, expected)
end subroutine expect

!> Checks: text, emphasis and a less-than sign are left for the site generator.
subroutine test_plain(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    call expect(error, 'ensure f(a)<f(b) holds *x* and **y**', 'ensure f(a)<f(b) holds *x* and **y**')
end subroutine test_plain

!> Checks: aliases are replaced, in text, in links and in code, as FORD does.
subroutine test_aliases(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(markdown_options_t) :: options

    options%aliases = [map_entry_t('url', '..'), map_entry_t('media', '../media')]
    call expect(error, 'See |url|/lists and ![x](|media|/a.png).', 'See ../lists and ![x](../media/a.png).', options)
    if (allocated(error)) return
    call expect(error, '```'//NL//'x = "|url|"'//NL//'```', '```'//NL//'x = ".."'//NL//'```', options)
end subroutine test_aliases

!> Checks: admonitions become quotes with a title, as a block or on one line.
subroutine test_admonitions(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    call expect(error, '@note'//NL//'Text here.'//NL//'@endnote', &
                NL//'> **Note**'//NL//'>'//NL//'> Text here.'//NL)
    if (allocated(error)) return
    call expect(error, '@warning Careful.', NL//'> **Warning**'//NL//'>'//NL//'> Careful.'//NL)
end subroutine test_admonitions

!> Checks: math in `\( \)` and `\[ \]` is written with dollar signs.
subroutine test_math(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    call expect(error, 'Inline \(x^2\) and'//NL//'\['//NL//'y = 1'//NL//'\]', &
                'Inline $x^2$ and'//NL//'$$'//NL//'y = 1'//NL//'$$')
end subroutine test_math

!> Checks: a heading has an anchor with the id that links use: one given with `{#id}`, or with the `toc`
!> extension one made from its text, unique on the page; `[TOC]` is removed.
subroutine test_heading_ids(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    type(markdown_options_t) :: toc

    call expect(error, '# A title'//NL//NL//'## Given {#mine}', '# A title'//NL//NL//'## <a id="mine"></a>Given')
    if (allocated(error)) return
    toc%toc = .true.
    call expect(error, '# A title'//NL//NL//'## Given {#mine}'//NL//NL//'[TOC]'//NL//NL//'## A title', &
                '# <a id="a-title"></a>A title'//NL//NL//'## <a id="mine"></a>Given'//NL//NL//NL//NL// &
                '## <a id="a-title_1"></a>A title', toc)
end subroutine test_heading_ids

!> Checks: a link to an HTML page of the project goes to its Markdown file, also when it is split over
!> two lines; a link to another site is left as it is.
subroutine test_links(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    call expect(error, 'A [link](other.html#part) and [web](https://x.org/a.html).', &
                'A [link](other.md#part) and [web](https://x.org/a.html).')
    if (allocated(error)) return
    call expect(error, 'A [link](other.html#'//NL//'part) here.', 'A [link](other.md#part)'//NL//'here.')
end subroutine test_links

!> Checks: inside fenced code, headings and math are left as they are.
subroutine test_fenced(error)
    type(error_type), allocatable, intent(out) :: error  !! the failure, if any
    call expect(error, '~~~'//NL//'# not a heading'//NL//'\(x\)'//NL//'~~~', '~~~'//NL//'# not a heading'//NL//'\(x\)'//NL//'~~~')
end subroutine test_fenced

end module test_markdown
