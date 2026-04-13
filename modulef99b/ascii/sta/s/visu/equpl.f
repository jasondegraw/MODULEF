      subroutine equpl(p1,p2,p3,plan)
c     renvoie plan = equation du plan passant par p1,p2,p3
      real  p1(3),p2(3),p3(3)
      real plan(4)

      double precision v1(3),v2(3),v(3),d
      integer i
         
      do i=1,3
        v1(i)=p2(i)-p1(i)
        v2(i)=p3(i)-p1(i)
      enddo
      v(1)=v1(2)*v2(3)-v2(2)*v1(3)
      v(2)=v1(3)*v2(1)-v2(3)*v1(1)
      v(3)=v1(1)*v2(2)-v2(1)*v1(2)
      d=sqrt(v(1)**2+v(2)**2+v(3)**2)
      if(d.eq.0.D00)then
        d=1.D00
      endif
      plan(1)=v(1)/d
      plan(2)=v(2)/d
      plan(3)=v(3)/d
      plan(4)=-(plan(1)*p1(1)+plan(2)*p1(2)+plan(3)*p1(3))
      end
