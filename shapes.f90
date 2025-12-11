module shapes_module
  implicit none

  type, abstract :: shape
  contains
    procedure(area_ifc), deferred :: area
    procedure(perimeter_ifc), deferred :: perimeter
  end type shape

  abstract interface
     function area_ifc(self) result(a)
       import :: shape
       class(shape), intent(in) :: self
       real :: a
     end function area_ifc

     function perimeter_ifc(self) result(p)
       import :: shape
       class(shape), intent(in) :: self
       real :: p
     end function perimeter_ifc
  end interface

  ! -------- Right triangle --------
  type, extends(shape) :: right_triangle
     real :: a, b
  contains
     procedure :: area => rt_area
     procedure :: perimeter => rt_perimeter
  end type right_triangle

  ! -------- Rectangle --------
  type, extends(shape) :: rectangle
     real :: width, height
  contains
     procedure :: area => rect_area
     procedure :: perimeter => rect_perimeter
  end type rectangle
  ! -------- General triangle --------
  type, extends(shape) :: triangle_xy
     real :: x1, y1
     real :: x2, y2
     real :: x3, y3
  contains
     procedure :: area => tri_area
     procedure :: perimeter => tri_perimeter
  end type triangle_xy

contains

  ! ---- right triangle area/perimeter ----
  function rt_area(self) result(A)
    class(right_triangle), intent(in) :: self
    real :: A
    A = 0.5 * self%a * self%b
  end function rt_area

  function rt_perimeter(self) result(P)
    class(right_triangle), intent(in) :: self
    real :: P, c
    c = sqrt(self%a**2 + self%b**2)
    P = self%a + self%b + c
  end function rt_perimeter

  ! ---- rectangle area/perimeter ----
  function rect_area(self) result(A)
    class(rectangle), intent(in) :: self
    real :: A
    A = self%width * self%height
  end function rect_area

  function rect_perimeter(self) result(P)
    class(rectangle), intent(in) :: self
    real :: P
    P = 2.0 * (self%width + self%height)
  end function rect_perimeter
  ! ---- triangle_xy area ----
  function tri_area(self) result(A)
    class(triangle_xy), intent(in) :: self
    real :: A
    A = 0.5 * abs( self%x1*(self%y2-self%y3) &
                 + self%x2*(self%y3-self%y1) &
                 + self%x3*(self%y1-self%y2) )
  end function tri_area

  ! ---- triangle_xy perimeter ----
  function tri_perimeter(self) result(P)
    class(triangle_xy), intent(in) :: self
    real :: P, d12, d23, d31

    d12 = sqrt( (self%x2-self%x1)**2 + (self%y2-self%y1)**2 )
    d23 = sqrt( (self%x3-self%x2)**2 + (self%y3-self%y2)**2 )
    d31 = sqrt( (self%x1-self%x3)**2 + (self%y1-self%y3)**2 )

    P = d12 + d23 + d31
  end function tri_perimeter

end module shapes_module
