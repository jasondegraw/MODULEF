      real function cangln(pp,ptf)
      integer ptf
      real pp(3,4)
c     prdscl entre la normale au triangle pp et la direction de l'observateur 
      include 'td2d.ins'
c===============================================================================
      double precision v1(3),v2(3),do(3),w(3),d1,d2,dd
      integer k

      do k=1,3
        v1(k)=pp(k,2)-pp(k,1)
        v2(k)=pp(k,3)-pp(k,1)
        do(k)=pobs(k,ptf)-pvu(k,ptf)
      enddo
      dd=do(1)**2+do(2)**2+do(3)**2
      if(dd.le.0.D0)then
        cangln=0.d0
        return
      endif
      dd=sqrt(dd)
      do k=1,3
        do(k)=do(k)/dd
      enddo
      call dprdvc(v1,v2,w)
      d1=w(1)**2+w(2)**2+w(3)**2
      if(d1.le.0.D0)then
        cangln=0.d0
        return
      endif
      d1=sqrt(d1)
      do k=1,3
        w(k)=w(k)/d1
      enddo
      cangln=abs(do(1)*w(1) + do(2)*w(2) + do(3)*w(3))
      end
