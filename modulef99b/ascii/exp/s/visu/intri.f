      logical function intri(p1,p2,p3,p0,dim)
c        p0 est'il dans la face p1,p2,p3
      integer dim
      real p1(dim),p2(dim),p3(dim),p0(dim)

      external surface
      real surface

      real surf,s1,s2,s3,eps
      integer k
      data eps/1.D-5/
        
      intri=.false.
      do k=1,dim
        if( p0(k).lt.min(p1(k),p2(k),p3(k))*(1.-eps)
     +  .or.p0(k).gt.max(p1(k),p2(k),p3(k))*(1.+eps))then
c          print*,'INTRI: PT en DEHORS...'
c          print*,'       p0=',p0,' p1=',p1,' p2=',p2,' p3=',p3
          return
        endif
      enddo
      surf=surface(p1,p2,p3,dim)
      if(surf.lt.0.)then
        print*,'INTRI: TRIANGLE MAL ORIENTE...',surf,dim
        print*,' p0=',p0,' p1=',p1,' p2=',p2,' p3=',p3
        surf=-surf
      elseif(surf.eq.0)then
        print*,'INTRI: TRIANGLE NUL...',surf,dim
        print*,' p0=',p0,' p1=',p1,' p2=',p2,' p3=',p3
        surf=1.
      endif
      s1=surface(p1,p2,p0,dim)/surf
      if( s1.lt.-eps.or.s1.gt.1.+eps)then   ! p0 hors de la face
        return
      endif
      s2=surface(p2,p3,p0,dim)/surf
      if( s2.lt.-eps.or.s2.gt.1.+eps)then   ! p0 hors de la face
        return
      endif
      s3=surface(p3,p1,p0,dim)/surf
      if( s3.lt.-eps.or.s3.gt.1.+eps)then   ! p0 hors de la face
        return
      endif
      if(s1+s2+s3.gt.1.+eps )then  ! p0 hors de la face
        return
      endif
      intri=.true.
      end
