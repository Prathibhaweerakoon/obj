program test_shapes
    use shapes_module
    implicit none

    class(shape), allocatable :: s

    type(right_triangle) :: rt
    type(rectangle) :: r
    type(triangle_xy) :: t   ! <--- ADD THIS

    ! ===== Test right triangle =====
    rt%a = 3.0
    rt%b = 4.0

    allocate(s, source=rt)
    print *, "RT area =", s%area()
    print *, "RT perimeter =", s%perimeter()

    ! ===== Test rectangle =====
    if (allocated(s)) deallocate(s)

    r%width  = 3.0
    r%height = 2.0

    allocate(s, source=r)
    print *, "Rect area =", s%area()
    print *, "Rect perimeter =", s%perimeter()

    ! ===== Test triangle_xy =====
    if (allocated(s)) deallocate(s)

    t%x1 = 0.0;  t%y1 = 0.0
    t%x2 = 3.0;  t%y2 = 0.0
    t%x3 = 0.0;  t%y3 = 4.0

    allocate(s, source=t)
    print *, "Triangle area =", s%area()
    print *, "Triangle perimeter =", s%perimeter()

end program test_shapes
