module vector_module
  implicit none

  integer, parameter :: rkind = kind(1.0)

  type :: vector2d
     real(rkind) :: x
     real(rkind) :: y
   contains
     procedure :: sum
  end type vector2d

contains

  function sum(self, other) result(out)
    class(vector2d), intent(in) :: self
    type(vector2d), intent(in)  :: other
    type(vector2d) :: out

    out%x = self%x + other%x
    out%y = self%y + other%y
  end function sum

end module vector_module
