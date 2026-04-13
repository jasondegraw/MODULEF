      real  function surface(p1,p2,p3,dim)
c     renvoie le surface du triangle defini par les 3 sommets
      integer dim
      real p1(dim),p2(dim),p3(dim)
c-----------------------------------------------------------------------
      integer k  
      double precision v1(3),v2(3),v(3)

      do k=1,dim
        v1(k)=p2(k)-p1(k)
        v2(k)=p3(k)-p1(k)
      enddo
      if(dim.eq.2)then
        surface=v1(1)*v2(2)-v2(1)*v1(2)
      else
        call dprdvc(v1,v2,v)
        surface=sqrt(v(1)**2 + v(2)**2 + v(3)**2)
      endif
      surface=0.5*surface
      end
