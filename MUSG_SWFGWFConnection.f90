module MUSG_SWFGWFConnection
    ! Vertical SWF-GWF links when the SWF plan mesh is not the GWF template.
    ! Overlap area is the intersection of the same control-volume pieces used for xyArea.

    use KindParameters
    use GeneralRoutines, only: MAX_STR, ialloc, AllocChk, Msg, WarnMsg, TmpSTR
    use ErrorHandling, only: ERR_INVALID_INPUT, HandleError
    use NumericalMesh, only: mesh
    use MUSG_Core, only: ModflowDomain, ModflowProject, NodalControlVolume

    implicit none
    private

    public :: BuildSWFGWFConnections

    real(dp), parameter :: NODE_MATCH_M = 1.0d-3
    real(dp), parameter :: AREA_SLIVER = 1.0d-6
    real(dp), parameter :: AREA_TOL_FRAC = 0.01d0
    integer(i4), parameter :: POLY_MAX = 16

contains

    !----------------------------------------------------------------------
    subroutine BuildSWFGWFConnections(Modflow, TMPLT)
        ! Fill Modflow%SWF connection arrays. Matched meshes keep the 1:1 writer path.
        implicit none
        type(ModflowProject), intent(inout) :: Modflow
        type(mesh), intent(in) :: TMPLT

        integer(i4) :: nTop

        Modflow%SWF%SWFGW_Matched = .true.
        Modflow%SWF%nSWFGWC = 0
        if (allocated(Modflow%SWF%SWFGW_IFNO)) deallocate(Modflow%SWF%SWFGW_IFNO)
        if (allocated(Modflow%SWF%SWFGW_IGWF)) deallocate(Modflow%SWF%SWFGW_IGWF)
        if (allocated(Modflow%SWF%SWFGW_AREA)) deallocate(Modflow%SWF%SWFGW_AREA)

        if (Modflow%GWF%nCells < 1 .or. Modflow%SWF%nCells < 1) return
        if (PlanMeshesMatch(Modflow%SWF, TMPLT)) return

        if (NodalControlVolume) then
            nTop = TMPLT%nNodes
        else
            nTop = TMPLT%nElements
        end if
        if (nTop < 1) return

        call OverlapConnections(Modflow, TMPLT, nTop)
    end subroutine BuildSWFGWFConnections

    !----------------------------------------------------------------------
    logical function PlanMeshesMatch(SWF, TMPLT)
        implicit none
        type(ModflowDomain), intent(in) :: SWF
        type(mesh), intent(in) :: TMPLT
        integer(i4) :: i, j

        PlanMeshesMatch = .false.
        if (SWF%nNodes /= TMPLT%nNodes) return
        if (SWF%nElements /= TMPLT%nElements) return
        if (SWF%nNodesPerElement /= TMPLT%nNodesPerElement) return
        if (.not. allocated(SWF%node) .or. .not. allocated(TMPLT%node)) return
        if (.not. allocated(SWF%idNode) .or. .not. allocated(TMPLT%idNode)) return
        do i = 1, SWF%nNodes
            if (abs(SWF%node(i)%x - TMPLT%node(i)%x) > NODE_MATCH_M) return
            if (abs(SWF%node(i)%y - TMPLT%node(i)%y) > NODE_MATCH_M) return
        end do
        do i = 1, SWF%nElements
            do j = 1, SWF%nNodesPerElement
                if (SWF%idNode(j, i) /= TMPLT%idNode(j, i)) return
            end do
        end do
        PlanMeshesMatch = .true.
    end function PlanMeshesMatch

    !----------------------------------------------------------------------
    subroutine OverlapConnections(Modflow, TMPLT, nTop)
        implicit none
        type(ModflowProject), intent(inout) :: Modflow
        type(mesh), intent(in) :: TMPLT
        integer(i4), intent(in) :: nTop

        real(dp), allocatable :: gx(:,:), gy(:,:)
        real(dp), allocatable :: sx(:,:), sy(:,:)
        integer(i4), allocatable :: gOwner(:), sOwner(:)
        integer(i4) :: nG, nS
        integer(i4), allocatable :: hitS(:), hitG(:)
        real(dp), allocatable :: hitA(:)
        integer(i4) :: nHit, nCap, nOut
        integer(i4), allocatable :: head(:), bpiece(:), bnext(:)
        integer(i4), allocatable :: seen(:)
        integer(i4) :: nbinx, nbiny, nbin, nEdge, nEdgeCap, stamp
        real(dp) :: xmin, xmax, ymin, ymax, bin
        real(dp), allocatable :: sumS(:), sumG(:)
        integer(i4) :: nShort, nOverS, nOverG, iWorst
        real(dp) :: worstFrac

        call CollectPieces(TMPLT, Modflow%GWF, .true., gx, gy, gOwner, nG)
        call CollectPieces(Modflow%SWF%mesh, Modflow%GWF, .false., sx, sy, sOwner, nS)
        if (nG < 1 .or. nS < 1) then
            call HandleError(ERR_INVALID_INPUT, &
                'SWF and GWF plan meshes produced no control-volume pieces', &
                'BuildSWFGWFConnections')
        end if

        xmin = huge(1.0d0)
        xmax = -huge(1.0d0)
        ymin = huge(1.0d0)
        ymax = -huge(1.0d0)
        call PieceBounds(gx, gy, nG, xmin, xmax, ymin, ymax)
        call PieceBounds(sx, sy, nS, xmin, xmax, ymin, ymax)
        bin = sqrt(max(1.0d0, (xmax - xmin) * (ymax - ymin)) / real(max(1, nG), dp))
        if (bin < 1.0d0) bin = 1.0d0
        nbinx = min(2048, max(1, int((xmax - xmin) / bin) + 1))
        nbiny = min(2048, max(1, int((ymax - ymin) / bin) + 1))
        bin = max((xmax - xmin) / real(nbinx, dp), (ymax - ymin) / real(nbiny, dp), 1.0d0)
        nbin = nbinx * nbiny

        allocate(head(nbin), seen(nG), stat=ialloc)
        call AllocChk(ialloc, 'SWF-GWF bin heads')
        head = 0
        seen = 0
        nEdgeCap = max(16, nG * 4)
        allocate(bpiece(nEdgeCap), bnext(nEdgeCap), stat=ialloc)
        call AllocChk(ialloc, 'SWF-GWF bin edges')
        nEdge = 0
        call IndexPieces(gx, gy, nG, xmin, ymin, bin, nbinx, nbiny, head, bpiece, bnext, nEdge, nEdgeCap)

        nCap = max(16, nS * 2)
        allocate(hitS(nCap), hitG(nCap), hitA(nCap), stat=ialloc)
        call AllocChk(ialloc, 'SWF-GWF hit list')
        nHit = 0
        stamp = 0
        call QueryPieces(sx, sy, sOwner, nS, gx, gy, gOwner, nG, &
            xmin, ymin, bin, nbinx, nbiny, head, bpiece, bnext, seen, stamp, &
            hitS, hitG, hitA, nHit, nCap)

        if (nHit < 1) then
            call HandleError(ERR_INVALID_INPUT, &
                'SWF mesh does not overlap the GWF mesh', 'BuildSWFGWFConnections')
        end if
        call SortHits(nHit, hitS, hitG, hitA)
        call MergeHits(nHit, hitS, hitG, hitA, nOut)

        if (nOut < 1) then
            call HandleError(ERR_INVALID_INPUT, &
                'SWF-GWF overlap areas were all below the sliver tolerance', &
                'BuildSWFGWFConnections')
        end if

        allocate(Modflow%SWF%SWFGW_IFNO(nOut), Modflow%SWF%SWFGW_IGWF(nOut), &
                 Modflow%SWF%SWFGW_AREA(nOut), stat=ialloc)
        call AllocChk(ialloc, 'SWF-GWF connection arrays')
        Modflow%SWF%SWFGW_IFNO(1:nOut) = hitS(1:nOut)
        Modflow%SWF%SWFGW_IGWF(1:nOut) = hitG(1:nOut)
        Modflow%SWF%SWFGW_AREA(1:nOut) = hitA(1:nOut)
        Modflow%SWF%nSWFGWC = nOut
        Modflow%SWF%SWFGW_Matched = .false.

        allocate(sumS(Modflow%SWF%nCells), sumG(nTop), stat=ialloc)
        call AllocChk(ialloc, 'SWF-GWF area sums')
        sumS = 0.0d0
        sumG = 0.0d0
        call AccumulateAreas(nOut, hitS, hitG, hitA, sumS, sumG, Modflow%SWF%nCells, nTop)
        call ReportAreaBalance(Modflow, nTop, nOut, sumS, sumG, nShort, nOverS, nOverG, iWorst, worstFrac)

        write(TmpSTR, '(a,i0,a,i0,a,i0,a,i0,a,i0,a)') &
            'SWF-GWF connections ', nOut, ' (SWF cells ', Modflow%SWF%nCells, &
            ', GWF top cells ', nTop, ', pieces ', nS, '/', nG, ')'
        call Msg(trim(TmpSTR))
        if (nShort > 0 .or. nOverS > 0 .or. nOverG > 0) then
            write(TmpSTR, '(a,i0,a,i0,a,i0,a,i0,a,f8.4)') &
                'SWF-GWF area check: SWF cells short ', nShort, ', SWF over ', nOverS, &
                ', GWF over ', nOverG, ', worst cell ', iWorst, ', fraction ', worstFrac
            call WarnMsg(trim(TmpSTR))
        end if
    end subroutine OverlapConnections

    !----------------------------------------------------------------------
    subroutine CollectPieces(plan, host, isGWF, px, py, owner, nP)
        ! plan supplies the 2D nodes and elements. host supplies xSide (GWF after layering).
        implicit none
        type(mesh), intent(in) :: plan
        type(ModflowDomain), intent(in) :: host
        logical, intent(in) :: isGWF
        real(dp), allocatable, intent(out) :: px(:,:), py(:,:)
        integer(i4), allocatable, intent(out) :: owner(:)
        integer(i4), intent(out) :: nP

        integer(i4) :: i, j, j1, j2, nEst, cap
        real(dp) :: xc, yc, xs, ys, x1, y1, x2, y2
        logical :: useHostSide

        nEst = max(1, plan%nElements * 8)
        cap = nEst
        allocate(px(3, cap), py(3, cap), owner(cap), stat=ialloc)
        call AllocChk(ialloc, 'SWF-GWF pieces')
        nP = 0
        useHostSide = isGWF .and. allocated(host%element) .and. host%nElements >= plan%nElements

        if (.not. NodalControlVolume) then
            do i = 1, plan%nElements
                call AddElementPieces(plan, i, i, px, py, owner, nP, cap)
            end do
            return
        end if

        do i = 1, plan%nElements
            if (plan%nNodesPerElement == 3) then
                xc = plan%element(i)%xCircle
                yc = plan%element(i)%yCircle
            else
                xc = plan%element(i)%x
                yc = plan%element(i)%y
            end if
            do j = 1, plan%nNodesPerElement
                j1 = plan%idNode(j, i)
                if (j < plan%nNodesPerElement) then
                    j2 = plan%idNode(j + 1, i)
                else
                    j2 = plan%idNode(1, i)
                end if
                if (useHostSide) then
                    xs = host%element(i)%xSide(j)
                    ys = host%element(i)%ySide(j)
                else
                    xs = plan%element(i)%xSide(j)
                    ys = plan%element(i)%ySide(j)
                end if
                x1 = plan%node(j1)%x
                y1 = plan%node(j1)%y
                x2 = plan%node(j2)%x
                y2 = plan%node(j2)%y
                call AddTri(px, py, owner, nP, cap, j1, x1, y1, xs, ys, xc, yc)
                call AddTri(px, py, owner, nP, cap, j2, x2, y2, xc, yc, xs, ys)
            end do
        end do
    end subroutine CollectPieces

    !----------------------------------------------------------------------
    subroutine AddElementPieces(plan, iEl, cellId, px, py, owner, nP, cap)
        implicit none
        type(mesh), intent(in) :: plan
        integer(i4), intent(in) :: iEl, cellId
        real(dp), allocatable, intent(inout) :: px(:,:), py(:,:)
        integer(i4), allocatable, intent(inout) :: owner(:)
        integer(i4), intent(inout) :: nP, cap
        integer(i4) :: j, npe
        real(dp) :: x(4), y(4)

        npe = plan%nNodesPerElement
        do j = 1, min(4, npe)
            x(j) = plan%node(plan%idNode(j, iEl))%x
            y(j) = plan%node(plan%idNode(j, iEl))%y
        end do
        if (npe == 3) then
            call AddTri(px, py, owner, nP, cap, cellId, x(1), y(1), x(2), y(2), x(3), y(3))
        else if (npe >= 4) then
            call AddTri(px, py, owner, nP, cap, cellId, x(1), y(1), x(2), y(2), x(3), y(3))
            call AddTri(px, py, owner, nP, cap, cellId, x(1), y(1), x(3), y(3), x(4), y(4))
        end if
    end subroutine AddElementPieces

    !----------------------------------------------------------------------
    subroutine AddTri(px, py, owner, nP, cap, cellId, x1, y1, x2, y2, x3, y3)
        implicit none
        real(dp), allocatable, intent(inout) :: px(:,:), py(:,:)
        integer(i4), allocatable, intent(inout) :: owner(:)
        integer(i4), intent(inout) :: nP, cap
        integer(i4), intent(in) :: cellId
        real(dp), intent(in) :: x1, y1, x2, y2, x3, y3
        real(dp) :: area
        real(dp), allocatable :: px2(:,:), py2(:,:)
        integer(i4), allocatable :: own2(:)
        integer(i4) :: cap2

        area = abs(SignedTri(x1, y1, x2, y2, x3, y3))
        if (area < 1.0d-14) return
        if (nP >= cap) then
            cap2 = cap * 2
            allocate(px2(3, cap2), py2(3, cap2), own2(cap2), stat=ialloc)
            call AllocChk(ialloc, 'SWF-GWF piece grow')
            px2(:, 1:cap) = px(:, 1:cap)
            py2(:, 1:cap) = py(:, 1:cap)
            own2(1:cap) = owner(1:cap)
            call move_alloc(px2, px)
            call move_alloc(py2, py)
            call move_alloc(own2, owner)
            cap = cap2
        end if
        nP = nP + 1
        px(1, nP) = x1
        py(1, nP) = y1
        px(2, nP) = x2
        py(2, nP) = y2
        px(3, nP) = x3
        py(3, nP) = y3
        owner(nP) = cellId
    end subroutine AddTri

    !----------------------------------------------------------------------
    subroutine PieceBounds(px, py, nP, xmin, xmax, ymin, ymax)
        implicit none
        real(dp), intent(in) :: px(:,:), py(:,:)
        integer(i4), intent(in) :: nP
        real(dp), intent(inout) :: xmin, xmax, ymin, ymax
        if (nP < 1) return
        xmin = min(xmin, minval(px(:, 1:nP)))
        xmax = max(xmax, maxval(px(:, 1:nP)))
        ymin = min(ymin, minval(py(:, 1:nP)))
        ymax = max(ymax, maxval(py(:, 1:nP)))
    end subroutine PieceBounds

    !----------------------------------------------------------------------
    subroutine IndexPieces(px, py, nP, xmin, ymin, bin, nbinx, nbiny, &
            head, bpiece, bnext, nEdge, nEdgeCap)
        implicit none
        real(dp), intent(in) :: px(:,:), py(:,:)
        integer(i4), intent(in) :: nP, nbinx, nbiny
        real(dp), intent(in) :: xmin, ymin, bin
        integer(i4), intent(inout) :: head(:)
        integer(i4), allocatable, intent(inout) :: bpiece(:), bnext(:)
        integer(i4), intent(inout) :: nEdge, nEdgeCap
        integer(i4) :: p, ix0, ix1, iy0, iy1, ix, iy, ib

        do p = 1, nP
            call BinRange(px(1:3, p), py(1:3, p), 3, xmin, ymin, bin, nbinx, nbiny, ix0, ix1, iy0, iy1)
            do iy = iy0, iy1
                do ix = ix0, ix1
                    ib = ix + (iy - 1) * nbinx
                    call PushEdge(ib, p, head, bpiece, bnext, nEdge, nEdgeCap)
                end do
            end do
        end do
    end subroutine IndexPieces

    !----------------------------------------------------------------------
    subroutine QueryPieces(sx, sy, sOwner, nS, gx, gy, gOwner, nG, &
            xmin, ymin, bin, nbinx, nbiny, head, bpiece, bnext, seen, stamp, &
            hitS, hitG, hitA, nHit, nCap)
        implicit none
        real(dp), intent(in) :: sx(:,:), sy(:,:), gx(:,:), gy(:,:)
        integer(i4), intent(in) :: sOwner(:), gOwner(:)
        integer(i4), intent(in) :: nS, nG, nbinx, nbiny
        real(dp), intent(in) :: xmin, ymin, bin
        integer(i4), intent(in) :: head(:), bpiece(:), bnext(:)
        integer(i4), intent(inout) :: seen(:), stamp
        integer(i4), allocatable, intent(inout) :: hitS(:), hitG(:)
        real(dp), allocatable, intent(inout) :: hitA(:)
        integer(i4), intent(inout) :: nHit, nCap
        integer(i4) :: s, ix0, ix1, iy0, iy1, ix, iy, e, p
        real(dp) :: area
        real(dp) :: ax(3), ay(3), bx(3), by(3)

        do s = 1, nS
            stamp = stamp + 1
            if (stamp == 0) then
                seen = 0
                stamp = 1
            end if
            call BinRange(sx(1:3, s), sy(1:3, s), 3, xmin, ymin, bin, nbinx, nbiny, ix0, ix1, iy0, iy1)
            ax = sx(1:3, s)
            ay = sy(1:3, s)
            do iy = iy0, iy1
                do ix = ix0, ix1
                    e = head(ix + (iy - 1) * nbinx)
                    do while (e /= 0)
                        p = bpiece(e)
                        if (p >= 1 .and. p <= nG) then
                            if (seen(p) /= stamp) then
                                seen(p) = stamp
                                if (BoxesOverlap(sx(1:3, s), sy(1:3, s), gx(1:3, p), gy(1:3, p))) then
                                    bx = gx(1:3, p)
                                    by = gy(1:3, p)
                                    call PolygonIntersectArea(ax, ay, 3, bx, by, 3, area)
                                    if (area > AREA_SLIVER) then
                                        call PushHit(sOwner(s), gOwner(p), area, hitS, hitG, hitA, nHit, nCap)
                                    end if
                                end if
                            end if
                        end if
                        e = bnext(e)
                    end do
                end do
            end do
        end do
    end subroutine QueryPieces

    !----------------------------------------------------------------------
    subroutine BinRange(x, y, n, xmin, ymin, bin, nbinx, nbiny, ix0, ix1, iy0, iy1)
        implicit none
        real(dp), intent(in) :: x(:), y(:), xmin, ymin, bin
        integer(i4), intent(in) :: n, nbinx, nbiny
        integer(i4), intent(out) :: ix0, ix1, iy0, iy1
        ix0 = min(nbinx, max(1, int((minval(x(1:n)) - xmin) / bin) + 1))
        ix1 = min(nbinx, max(1, int((maxval(x(1:n)) - xmin) / bin) + 1))
        iy0 = min(nbiny, max(1, int((minval(y(1:n)) - ymin) / bin) + 1))
        iy1 = min(nbiny, max(1, int((maxval(y(1:n)) - ymin) / bin) + 1))
    end subroutine BinRange

    !----------------------------------------------------------------------
    logical function BoxesOverlap(ax, ay, bx, by)
        implicit none
        real(dp), intent(in) :: ax(3), ay(3), bx(3), by(3)
        BoxesOverlap = .not. (maxval(ax) < minval(bx) .or. maxval(bx) < minval(ax) &
            .or. maxval(ay) < minval(by) .or. maxval(by) < minval(ay))
    end function BoxesOverlap

    !----------------------------------------------------------------------
    subroutine PushEdge(ib, p, head, bpiece, bnext, nEdge, nEdgeCap)
        implicit none
        integer(i4), intent(in) :: ib, p
        integer(i4), intent(inout) :: head(:)
        integer(i4), allocatable, intent(inout) :: bpiece(:), bnext(:)
        integer(i4), intent(inout) :: nEdge, nEdgeCap
        integer(i4), allocatable :: i2(:), i3(:)
        integer(i4) :: cap2

        if (nEdge >= nEdgeCap) then
            cap2 = nEdgeCap * 2
            allocate(i2(cap2), i3(cap2), stat=ialloc)
            call AllocChk(ialloc, 'SWF-GWF bin edge grow')
            i2(1:nEdgeCap) = bpiece(1:nEdgeCap)
            i3(1:nEdgeCap) = bnext(1:nEdgeCap)
            call move_alloc(i2, bpiece)
            call move_alloc(i3, bnext)
            nEdgeCap = cap2
        end if
        nEdge = nEdge + 1
        bpiece(nEdge) = p
        bnext(nEdge) = head(ib)
        head(ib) = nEdge
    end subroutine PushEdge

    !----------------------------------------------------------------------
    subroutine PushHit(iswf, igwf, area, hitS, hitG, hitA, nHit, nCap)
        implicit none
        integer(i4), intent(in) :: iswf, igwf
        real(dp), intent(in) :: area
        integer(i4), allocatable, intent(inout) :: hitS(:), hitG(:)
        real(dp), allocatable, intent(inout) :: hitA(:)
        integer(i4), intent(inout) :: nHit, nCap
        integer(i4), allocatable :: s2(:), g2(:)
        real(dp), allocatable :: a2(:)
        integer(i4) :: cap2

        if (nHit >= nCap) then
            cap2 = nCap * 2
            allocate(s2(cap2), g2(cap2), a2(cap2), stat=ialloc)
            call AllocChk(ialloc, 'SWF-GWF hit grow')
            s2(1:nCap) = hitS(1:nCap)
            g2(1:nCap) = hitG(1:nCap)
            a2(1:nCap) = hitA(1:nCap)
            call move_alloc(s2, hitS)
            call move_alloc(g2, hitG)
            call move_alloc(a2, hitA)
            nCap = cap2
        end if
        nHit = nHit + 1
        hitS(nHit) = iswf
        hitG(nHit) = igwf
        hitA(nHit) = area
    end subroutine PushHit

    !----------------------------------------------------------------------
    subroutine SortHits(n, isw, igw, ar)
        ! Heapsort by SWF cell, then GWF cell (Numerical Recipes pattern).
        implicit none
        integer(i4), intent(in) :: n
        integer(i4), intent(inout) :: isw(:), igw(:)
        real(dp), intent(inout) :: ar(:)
        integer(i4) :: i, j, l, ir, ts, tg
        real(dp) :: ta

        if (n < 2) return
        l = n / 2 + 1
        ir = n
        do
            if (l > 1) then
                l = l - 1
                ts = isw(l)
                tg = igw(l)
                ta = ar(l)
            else
                ts = isw(ir)
                tg = igw(ir)
                ta = ar(ir)
                isw(ir) = isw(1)
                igw(ir) = igw(1)
                ar(ir) = ar(1)
                ir = ir - 1
                if (ir == 1) then
                    isw(1) = ts
                    igw(1) = tg
                    ar(1) = ta
                    return
                end if
            end if
            i = l
            j = l + l
            do while (j <= ir)
                if (j < ir) then
                    if (isw(j) < isw(j + 1) .or. (isw(j) == isw(j + 1) .and. igw(j) < igw(j + 1))) j = j + 1
                end if
                if (ts < isw(j) .or. (ts == isw(j) .and. tg < igw(j))) then
                    isw(i) = isw(j)
                    igw(i) = igw(j)
                    ar(i) = ar(j)
                    i = j
                    j = j + j
                else
                    j = ir + 1
                end if
            end do
            isw(i) = ts
            igw(i) = tg
            ar(i) = ta
        end do
    end subroutine SortHits

    !----------------------------------------------------------------------
    subroutine MergeHits(nHit, hitS, hitG, hitA, nOut)
        implicit none
        integer(i4), intent(in) :: nHit
        integer(i4), intent(inout) :: hitS(:), hitG(:)
        real(dp), intent(inout) :: hitA(:)
        integer(i4), intent(out) :: nOut
        integer(i4) :: i, j
        real(dp) :: area

        nOut = 0
        i = 1
        do while (i <= nHit)
            j = i
            area = hitA(i)
            do while (j + 1 <= nHit)
                if (hitS(j + 1) /= hitS(i) .or. hitG(j + 1) /= hitG(i)) exit
                j = j + 1
                area = area + hitA(j)
            end do
            if (area > AREA_SLIVER .and. hitS(i) > 0 .and. hitG(i) > 0) then
                nOut = nOut + 1
                hitS(nOut) = hitS(i)
                hitG(nOut) = hitG(i)
                hitA(nOut) = area
            end if
            i = j + 1
        end do
    end subroutine MergeHits

    !----------------------------------------------------------------------
    subroutine AccumulateAreas(nOut, hitS, hitG, hitA, sumS, sumG, nS, nG)
        implicit none
        integer(i4), intent(in) :: nOut, nS, nG
        integer(i4), intent(in) :: hitS(:), hitG(:)
        real(dp), intent(in) :: hitA(:)
        real(dp), intent(inout) :: sumS(:), sumG(:)
        integer(i4) :: i

        do i = 1, nOut
            if (hitS(i) >= 1 .and. hitS(i) <= nS) sumS(hitS(i)) = sumS(hitS(i)) + hitA(i)
            if (hitG(i) >= 1 .and. hitG(i) <= nG) sumG(hitG(i)) = sumG(hitG(i)) + hitA(i)
        end do
    end subroutine AccumulateAreas

    !----------------------------------------------------------------------
    subroutine ReportAreaBalance(Modflow, nTop, nOut, sumS, sumG, nShort, nOverS, nOverG, iWorst, worstFrac)
        implicit none
        type(ModflowProject), intent(in) :: Modflow
        integer(i4), intent(in) :: nTop, nOut
        real(dp), intent(in) :: sumS(:), sumG(:)
        integer(i4), intent(out) :: nShort, nOverS, nOverG, iWorst
        real(dp), intent(out) :: worstFrac
        integer(i4) :: i
        real(dp) :: xy, frac

        nShort = 0
        nOverS = 0
        nOverG = 0
        iWorst = 0
        worstFrac = 0.0d0
        if (.false.) write(*,*) nOut
        do i = 1, Modflow%SWF%nCells
            xy = Modflow%SWF%cell(i)%xyArea
            if (xy <= AREA_SLIVER) cycle
            frac = (sumS(i) - xy) / xy
            if (abs(frac) > abs(worstFrac)) then
                worstFrac = frac
                iWorst = i
            end if
            if (sumS(i) < xy * (1.0d0 - AREA_TOL_FRAC)) nShort = nShort + 1
            if (sumS(i) > xy * (1.0d0 + AREA_TOL_FRAC)) nOverS = nOverS + 1
        end do
        do i = 1, nTop
            if (i > Modflow%GWF%nCells) exit
            xy = Modflow%GWF%cell(i)%xyArea
            if (xy <= AREA_SLIVER) cycle
            if (sumG(i) <= AREA_SLIVER) cycle
            frac = (sumG(i) - xy) / xy
            if (abs(frac) > abs(worstFrac)) then
                worstFrac = frac
                iWorst = i
            end if
            if (sumG(i) > xy * (1.0d0 + AREA_TOL_FRAC)) nOverG = nOverG + 1
        end do
    end subroutine ReportAreaBalance

    !----------------------------------------------------------------------
    subroutine PolygonIntersectArea(ax, ay, na, bx, by, nb, area)
        implicit none
        real(dp), intent(in) :: ax(:), ay(:), bx(:), by(:)
        integer(i4), intent(in) :: na, nb
        real(dp), intent(out) :: area
        real(dp) :: sx(POLY_MAX), sy(POLY_MAX), ox(POLY_MAX), oy(POLY_MAX)
        real(dp) :: sarea
        integer(i4) :: ns, nout, i, i2

        area = 0.0d0
        if (na < 3 .or. nb < 3 .or. na > POLY_MAX) return
        sarea = SignedPoly(bx, by, nb)
        if (abs(sarea) < 1.0d-18) return
        ns = na
        sx(1:na) = ax(1:na)
        sy(1:na) = ay(1:na)
        do i = 1, nb
            i2 = i + 1
            if (i2 > nb) i2 = 1
            call ClipHalfPlane(sx, sy, ns, bx(i), by(i), bx(i2), by(i2), sarea, ox, oy, nout)
            if (nout < 3) return
            ns = nout
            sx(1:ns) = ox(1:ns)
            sy(1:ns) = oy(1:ns)
        end do
        area = abs(SignedPoly(sx, sy, ns))
    end subroutine PolygonIntersectArea

    !----------------------------------------------------------------------
    subroutine ClipHalfPlane(sx, sy, ns, x0, y0, x1, y1, sarea, ox, oy, nout)
        implicit none
        real(dp), intent(in) :: sx(:), sy(:)
        integer(i4), intent(in) :: ns
        real(dp), intent(in) :: x0, y0, x1, y1, sarea
        real(dp), intent(out) :: ox(:), oy(:)
        integer(i4), intent(out) :: nout
        integer(i4) :: i, i2
        real(dp) :: c1, c2, denom, t, xi, yi
        logical :: in1, in2
        real(dp) :: side

        side = 1.0d0
        if (sarea < 0.0d0) side = -1.0d0
        nout = 0
        do i = 1, ns
            i2 = i + 1
            if (i2 > ns) i2 = 1
            c1 = side * ((x1 - x0) * (sy(i) - y0) - (y1 - y0) * (sx(i) - x0))
            c2 = side * ((x1 - x0) * (sy(i2) - y0) - (y1 - y0) * (sx(i2) - x0))
            in1 = c1 >= -1.0d-8
            in2 = c2 >= -1.0d-8
            if (in1 .and. in2) then
                call PushPoly(ox, oy, nout, sx(i2), sy(i2))
            else if (in1 .and. .not. in2) then
                denom = c1 - c2
                if (abs(denom) > 1.0d-18) then
                    t = c1 / denom
                    xi = sx(i) + t * (sx(i2) - sx(i))
                    yi = sy(i) + t * (sy(i2) - sy(i))
                    call PushPoly(ox, oy, nout, xi, yi)
                end if
            else if (.not. in1 .and. in2) then
                denom = c1 - c2
                if (abs(denom) > 1.0d-18) then
                    t = c1 / denom
                    xi = sx(i) + t * (sx(i2) - sx(i))
                    yi = sy(i) + t * (sy(i2) - sy(i))
                    call PushPoly(ox, oy, nout, xi, yi)
                end if
                call PushPoly(ox, oy, nout, sx(i2), sy(i2))
            end if
        end do
    end subroutine ClipHalfPlane

    !----------------------------------------------------------------------
    subroutine PushPoly(ox, oy, nout, x, y)
        implicit none
        real(dp), intent(inout) :: ox(:), oy(:)
        integer(i4), intent(inout) :: nout
        real(dp), intent(in) :: x, y
        if (nout >= POLY_MAX) return
        if (nout > 0) then
            if (abs(ox(nout) - x) < 1.0d-9 .and. abs(oy(nout) - y) < 1.0d-9) return
        end if
        nout = nout + 1
        ox(nout) = x
        oy(nout) = y
    end subroutine PushPoly

    !----------------------------------------------------------------------
    real(dp) function SignedPoly(x, y, n)
        implicit none
        real(dp), intent(in) :: x(:), y(:)
        integer(i4), intent(in) :: n
        integer(i4) :: i, i2
        SignedPoly = 0.0d0
        do i = 1, n
            i2 = i + 1
            if (i2 > n) i2 = 1
            SignedPoly = SignedPoly + x(i) * y(i2) - x(i2) * y(i)
        end do
        SignedPoly = 0.5d0 * SignedPoly
    end function SignedPoly

    !----------------------------------------------------------------------
    real(dp) function SignedTri(x1, y1, x2, y2, x3, y3)
        implicit none
        real(dp), intent(in) :: x1, y1, x2, y2, x3, y3
        SignedTri = 0.5d0 * ((x2 - x1) * (y3 - y1) - (x3 - x1) * (y2 - y1))
    end function SignedTri

end module MUSG_SWFGWFConnection
