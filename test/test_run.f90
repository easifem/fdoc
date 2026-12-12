module test_run
!! Running the whole program from a test. Tests of a suite run in parallel, but fdoc is meant to run once
!! per process: its settings and project are read on one thread, with functions whose results have a
!! length gfortran keeps in a static variable (see `example/slen_race.f90`). Two runs at once can then
!! cut each other's paths short, so tests take turns.
use fdoc, only: run
use fdoc_util, only: string_t
implicit none
private

public :: run_fdoc

contains

!> Run fdoc with `args`, once no other test is running it, and return its exit status.
integer function run_fdoc(args) result(status)
    type(string_t), intent(in) :: args(:)   !! the command line

    !$omp critical (fdoc_run)
    status = run(args)
    !$omp end critical (fdoc_run)
end function run_fdoc

end module test_run
