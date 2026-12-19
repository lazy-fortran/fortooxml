module ooxml_geometry
    !! DrawingML geometry (ECMA-376 Part 1, 20.1.9): a preset's or a custom
    !! geometry's adjust values, guides, paths, connection sites and text
    !! rectangle evaluated for a frame of w by h EMU into fortdoc's paths.
    !! Definitions come as the statements tools/presets.py describes, from
    !! ooxml_presets or from a custGeom element (geometry_of_xml).
    use iso_fortran_env, only: int64, real64
    use fortdoc, only: geom_path_t, PATH_MOVE, PATH_LINE, PATH_CUBIC, PATH_CLOSE, PATH_FILL_NONE, &
        PATH_FILL_NORM, PATH_FILL_LIGHTEN, PATH_FILL_LIGHTEN_LESS, PATH_FILL_DARKEN, PATH_FILL_DARKEN_LESS
    use ooxml_presets, only: preset_definition
    implicit none
    private

    public :: geometry_eval, preset_definition

    real(real64), parameter :: PI = acos(-1.0_real64)
    ! DrawingML's angles are in 60000ths of a degree
    real(real64), parameter :: TO_RAD = PI / 180.0_real64 / 60000.0_real64

    type :: vars_t
        character(len=32), allocatable :: name(:)
        real(real64), allocatable :: val(:)
        integer :: n = 0
    end type vars_t

contains

    subroutine geometry_eval(def, w, h, adj_name, adj_fmla, paths, text_box, sites)
        !! Definition `def` for a frame of w by h EMU, its adjust values
        !! `adj_name` set to the formulas `adj_fmla` (DrawingML's, with
        !! spaces) where the shape gives them: its paths in EMU from the
        !! frame's top left, its text box (l, t, r, b; the frame without a
        !! rectangle) and its connection sites (x, y).
        character(*), intent(in) :: def
        integer(int64), intent(in) :: w, h
        character(*), intent(in) :: adj_name(:), adj_fmla(:)
        type(geom_path_t), allocatable, intent(out) :: paths(:)
        integer(int64), intent(out) :: text_box(4)
        real, allocatable, intent(out) :: sites(:, :)
        type(vars_t) :: v
        character(len=:), allocatable :: st, tok(:)
        integer :: a, b, k, np
        real(real64) :: sx, sy, cx, cy, sub_x, sub_y
        logical :: given
        allocate (paths(0), sites(2, 0))
        text_box = [0_int64, 0_int64, w, h]
        call builtins(v, real(w, real64), real(h, real64))
        sx = 1
        sy = 1
        cx = 0
        cy = 0
        sub_x = 0
        sub_y = 0
        np = 0
        a = 1
        do while (a <= len(def))
            b = index(def(a:), ";")
            if (b == 0) then
                b = len(def) + 1
            else
                b = a + b - 1
            end if
            st = def(a:b - 1)
            a = b + 1
            call split(st, tok)
            if (size(tok) == 0) cycle
            select case (trim(tok(1)))
            case ("v")
                given = .false.
                do k = 1, size(adj_name)
                    if (adj_name(k) /= tok(2)) cycle
                    call put(v, tok(2), formula(v, adj_fmla(k)))
                    given = .true.
                end do
                if (.not. given) call put(v, tok(2), formula(v, unpack_commas(tok(3))))
            case ("g")
                call put(v, tok(2), formula(v, unpack_commas(tok(3))))
            case ("x")
                sites = reshape([sites, real(value(v, tok(3))), real(value(v, tok(4)))], [2, size(sites, 2) + 1])
            case ("r")
                text_box = nint([value(v, tok(2)), value(v, tok(3)), value(v, tok(4)), value(v, tok(5))], int64)
            case ("p")
                np = np + 1
                paths = [paths, geom_path_t(ops=[integer ::], pts=reshape([real ::], [2, 0]))]
                sx = 1
                sy = 1
                if (value(v, tok(2)) > 0) sx = real(w, real64) / value(v, tok(2))
                if (value(v, tok(3)) > 0) sy = real(h, real64) / value(v, tok(3))
                select case (trim(tok(4)))
                case ("n"); paths(np)%fill = PATH_FILL_NONE
                case ("l"); paths(np)%fill = PATH_FILL_LIGHTEN
                case ("m"); paths(np)%fill = PATH_FILL_LIGHTEN_LESS
                case ("d"); paths(np)%fill = PATH_FILL_DARKEN
                case ("e"); paths(np)%fill = PATH_FILL_DARKEN_LESS
                case default; paths(np)%fill = PATH_FILL_NORM
                end select
                paths(np)%stroke = tok(5) /= "0"
            case ("m", "l")
                if (np == 0) cycle
                cx = sx * value(v, tok(2))
                cy = sy * value(v, tok(3))
                if (tok(1) == "m") then
                    sub_x = cx
                    sub_y = cy
                    call add(paths(np), PATH_MOVE, [cx, cy])
                else
                    call add(paths(np), PATH_LINE, [cx, cy])
                end if
            case ("q")
                if (np == 0) cycle
                ! a quadratic as the cubic through the same points
                block
                    real(real64) :: q(4)
                    q = [sx * value(v, tok(2)), sy * value(v, tok(3)), sx * value(v, tok(4)), sy * value(v, tok(5))]
                    call add(paths(np), PATH_CUBIC, [cx + 2 * (q(1) - cx) / 3, cy + 2 * (q(2) - cy) / 3, &
                        q(3) + 2 * (q(1) - q(3)) / 3, q(4) + 2 * (q(2) - q(4)) / 3, q(3), q(4)])
                    cx = q(3)
                    cy = q(4)
                end block
            case ("c")
                if (np == 0) cycle
                block
                    real(real64) :: c(6)
                    integer :: j
                    do j = 1, 6
                        c(j) = value(v, tok(j + 1))
                    end do
                    c(1:5:2) = sx * c(1:5:2)
                    c(2:6:2) = sy * c(2:6:2)
                    call add(paths(np), PATH_CUBIC, c)
                    cx = c(5)
                    cy = c(6)
                end block
            case ("a")
                if (np == 0) cycle
                call arc(paths(np), cx, cy, sx * value(v, tok(2)), sy * value(v, tok(3)), value(v, tok(4)), &
                    value(v, tok(5)))
            case ("z")
                if (np == 0) cycle
                call add(paths(np), PATH_CLOSE, [real(real64) ::])
                cx = sub_x
                cy = sub_y
            end select
        end do
    end subroutine geometry_eval

    subroutine arc(p, cx, cy, wr, hr, st_ang, sw_ang)
        !! DrawingML's arcTo from the current point (cx, cy), which it moves:
        !! the ellipse of radii wr, hr through it at the angle st_ang, swept
        !! by sw_ang (60000ths of a degree, angles as seen, not the
        !! ellipse's parameter), as cubic Béziers of at most a quarter turn.
        type(geom_path_t), intent(inout) :: p
        real(real64), intent(inout) :: cx, cy
        real(real64), intent(in) :: wr, hr, st_ang, sw_ang
        real(real64) :: t1, t2, ox, oy, dt, k, ta, tb, sweep
        integer :: n, j
        if (wr == 0 .or. hr == 0) return
        sweep = sw_ang * TO_RAD
        t1 = param(st_ang * TO_RAD)
        if (abs(sweep) >= 2 * PI) then
            t2 = t1 + sign(2 * PI, sweep)
        else
            t2 = param(st_ang * TO_RAD + sweep)
            if (sweep > 0) then
                do while (t2 < t1)
                    t2 = t2 + 2 * PI
                end do
            else if (sweep < 0) then
                do while (t2 > t1)
                    t2 = t2 - 2 * PI
                end do
            else
                return
            end if
        end if
        ox = cx - wr * cos(t1)
        oy = cy - hr * sin(t1)
        n = max(1, ceiling(abs(t2 - t1) / (PI / 2) - 1e-9_real64))
        dt = (t2 - t1) / n
        k = 4.0_real64 / 3.0_real64 * tan(dt / 4)
        do j = 1, n
            ta = t1 + (j - 1) * dt
            tb = ta + dt
            call add(p, PATH_CUBIC, [ox + wr * (cos(ta) - k * sin(ta)), oy + hr * (sin(ta) + k * cos(ta)), &
                ox + wr * (cos(tb) + k * sin(tb)), oy + hr * (sin(tb) - k * cos(tb)), &
                ox + wr * cos(tb), oy + hr * sin(tb)])
        end do
        cx = ox + wr * cos(t2)
        cy = oy + hr * sin(t2)
    contains
        real(real64) function param(a)
            !! The ellipse's parameter of the point seen at angle a.
            real(real64), intent(in) :: a
            param = atan2(wr * sin(a), hr * cos(a))
            ! the same turn as a, so that sweeps of whole turns stay whole
            param = param + 2 * PI * nint((a - param) / (2 * PI))
        end function param
    end subroutine arc

    subroutine add(p, op, xy)
        type(geom_path_t), intent(inout) :: p
        integer, intent(in) :: op
        real(real64), intent(in) :: xy(:)
        p%ops = [p%ops, op]
        if (size(xy) > 0) p%pts = reshape([p%pts, real(xy)], [2, size(p%pts, 2) + size(xy) / 2])
    end subroutine add

    real(real64) function formula(v, f) result(x)
        !! A guide's formula (ECMA-376 Part 1, 20.1.10.30) evaluated.
        type(vars_t), intent(in) :: v
        character(*), intent(in) :: f
        character(len=:), allocatable :: t(:)
        real(real64) :: a(3)
        integer :: j
        call split(f, t)
        x = 0
        if (size(t) == 0) return
        a = 0
        do j = 2, min(4, size(t))
            a(j - 1) = value(v, t(j))
        end do
        select case (trim(t(1)))
        case ("*/")
            if (a(3) /= 0) x = a(1) * a(2) / a(3)
        case ("+-")
            x = a(1) + a(2) - a(3)
        case ("+/")
            if (a(3) /= 0) x = (a(1) + a(2)) / a(3)
        case ("?:")
            x = merge(a(2), a(3), a(1) > 0)
        case ("abs")
            x = abs(a(1))
        case ("at2")
            x = atan2(a(2), a(1)) / TO_RAD
        case ("cat2")
            x = a(1) * cos(atan2(a(3), a(2)))
        case ("sat2")
            x = a(1) * sin(atan2(a(3), a(2)))
        case ("cos")
            x = a(1) * cos(a(2) * TO_RAD)
        case ("sin")
            x = a(1) * sin(a(2) * TO_RAD)
        case ("tan")
            x = a(1) * tan(a(2) * TO_RAD)
        case ("max")
            x = max(a(1), a(2))
        case ("min")
            x = min(a(1), a(2))
        case ("mod")
            x = sqrt(a(1)**2 + a(2)**2 + a(3)**2)
        case ("pin")
            x = max(a(1), min(a(3), a(2)))
        case ("sqrt")
            x = sqrt(max(0.0_real64, a(1)))
        case ("val")
            x = a(1)
        end select
    end function formula

    real(real64) function value(v, t) result(x)
        !! A number, or the value of a guide or built-in name.
        type(vars_t), intent(in) :: v
        character(*), intent(in) :: t
        integer :: j, ios
        x = 0
        if (len_trim(t) == 0) return
        ! names first: 3cd4 is one
        do j = v%n, 1, -1
            if (v%name(j) == t) then
                x = v%val(j)
                return
            end if
        end do
        read (t, *, iostat=ios) x
        if (ios /= 0) x = 0
    end function value

    subroutine put(v, name, x)
        type(vars_t), intent(inout) :: v
        character(*), intent(in) :: name
        real(real64), intent(in) :: x
        character(len=32), allocatable :: n2(:)
        real(real64), allocatable :: v2(:)
        if (.not. allocated(v%name)) allocate (v%name(64), v%val(64))
        if (v%n == size(v%name)) then
            allocate (n2(2 * v%n), v2(2 * v%n))
            n2(:v%n) = v%name(:v%n)
            v2(:v%n) = v%val(:v%n)
            call move_alloc(n2, v%name)
            call move_alloc(v2, v%val)
        end if
        v%n = v%n + 1
        v%name(v%n) = name
        v%val(v%n) = x
    end subroutine put

    subroutine builtins(v, w, h)
        !! The names every geometry may use (20.1.10.30's built-in guides).
        type(vars_t), intent(inout) :: v
        real(real64), intent(in) :: w, h
        real(real64) :: ss
        integer :: j
        integer, parameter :: DW(8) = [2, 3, 4, 5, 6, 8, 10, 32], DS(6) = [2, 4, 6, 8, 16, 32]
        character(len=8) :: s
        ss = min(w, h)
        call put(v, "w", w)
        call put(v, "h", h)
        call put(v, "l", 0.0_real64)
        call put(v, "t", 0.0_real64)
        call put(v, "r", w)
        call put(v, "b", h)
        call put(v, "hc", w / 2)
        call put(v, "vc", h / 2)
        call put(v, "ss", ss)
        call put(v, "ls", max(w, h))
        do j = 1, size(DW)
            write (s, '(i0)') DW(j)
            call put(v, "wd" // trim(s), w / DW(j))
            call put(v, "hd" // trim(s), h / DW(j))
        end do
        do j = 1, size(DS)
            write (s, '(i0)') DS(j)
            call put(v, "ssd" // trim(s), ss / DS(j))
        end do
        call put(v, "cd2", 10800000.0_real64)
        call put(v, "cd4", 5400000.0_real64)
        call put(v, "cd8", 2700000.0_real64)
        call put(v, "3cd4", 16200000.0_real64)
        call put(v, "3cd8", 8100000.0_real64)
        call put(v, "5cd8", 13500000.0_real64)
        call put(v, "7cd8", 18900000.0_real64)
    end subroutine builtins

    function unpack_commas(t) result(f)
        character(*), intent(in) :: t
        character(len=:), allocatable :: f
        integer :: j
        f = trim(t)
        do j = 1, len(f)
            if (f(j:j) == ",") f(j:j) = " "
        end do
    end function unpack_commas

    subroutine split(s, tok)
        !! The words of s.
        character(*), intent(in) :: s
        character(len=:), allocatable, intent(out) :: tok(:)
        integer :: j, n, start, width
        n = 0
        width = 1
        start = 0
        do j = 1, len(s) + 1
            if (j <= len(s)) then
                if (s(j:j) /= " ") then
                    if (start == 0) start = j
                    cycle
                end if
            end if
            if (start > 0) then
                n = n + 1
                width = max(width, j - start)
                start = 0
            end if
        end do
        allocate (character(len=width) :: tok(n))
        n = 0
        start = 0
        do j = 1, len(s) + 1
            if (j <= len(s)) then
                if (s(j:j) /= " ") then
                    if (start == 0) start = j
                    cycle
                end if
            end if
            if (start > 0) then
                n = n + 1
                tok(n) = s(start:j - 1)
                start = 0
            end if
        end do
    end subroutine split

end module ooxml_geometry
