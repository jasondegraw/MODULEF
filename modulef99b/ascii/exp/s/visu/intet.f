      logical function intet(p1,p2,p3,p4,pt)
c     pt est'il dans le tetraedre p1,p2,p3,p4
      integer dim
      parameter(dim=3)
      real pt(dim),p1(dim),p2(dim),p3(dim),p4(dim)
      external volume
      real volume
c ======================================================================
      real v1,v2,v3,v4,vol,eps
      integer k
      data eps/1.e-5/

      intet=.false.
      do k=1,dim
        if( pt(k).lt.min(p1(k),p2(k),p3(k),p4(k))*(1.-eps)
     +  .or.pt(k).gt.max(p1(k),p2(k),p3(k),p4(k))*(1.+eps)
     +  )then
          return
        endif
      enddo
      vol=volume(p1,p2,p3,p4)
      v1=volume(pt,p2,p3,p4)/vol
      if(v1.lt.-eps.or.v1.gt.1.+eps)then  ! hors du tetraedre
        return
      endif
      v2=volume(p1,pt,p3,p4)/vol
      if(v2.lt.-eps.or.v2.gt.1.+eps)then  ! hors du tetraedre
        return
      endif
      v3=volume(p1,p2,pt,p4)/vol
      if(v3.lt.-eps.or.v3.gt.1.+eps)then  ! hors du tetraedre
        return
      endif
      v4=volume(p1,p2,p3,pt)/vol
      if(v4.lt.-eps.or.v4.gt.1.+eps)then  ! hors du tetraedre
        return
      endif
      intet=.true.
      end
