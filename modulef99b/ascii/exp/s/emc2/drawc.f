       logical function drawc(c)
       real c(0:3)
c
c     trace le cercle c
c
      include 'emc2_cr8.ins'
c
       external atang2
       real atang2
 
       real alpha,alpha1,alpha2,dalpha,msq(4)
       real cmsq(0:3),p(0:5,2)
       integer i,topo
c
      drawc=.false.
      if(c(0).le.point)return
      call inqmsq(msq(1),msq(2),msq(3),msq(4))
      cmsq(0)=sqrt((msq(2)-msq(1))**2 + (msq(4)-msq(3))**2)/2.
      cmsq(1)=(msq(1)+msq(2))/2.
      cmsq(2)=(msq(3)+msq(4))/2.
      call topocc(c,cmsq,topo)
      if(topo.eq.0 .or. topo.eq.2)then
        drawc=.false.
        return
      endif
      alpha1 = 0.
      alpha2 = 2.*pi
      if(topo.eq.3) then
c       intersection des 2 cercles
        call itc1c2(p,c,cmsq)
        if(p(0,1).eq.point.and.p(0,2).eq.point) then
          do 2 i=1,2
            p(1,i)=p(1,i)-c(1)
            p(2,i)=p(2,i)-c(2)
2         continue
          alpha1=atang2(p(2,1),p(1,1))
          alpha2=atang2(p(2,2),p(1,2))
          if(alpha2-alpha1 .le .0.)then
            alpha2=alpha2+2.*pi
          endif
        endif
      endif
      dalpha = 2.*pi/min(max( (c(0) * 200.)/cmsq(0),20.),3000.)
      call mov2to(c(1)+c(0)*cos(alpha1),c(2)+c(0)*sin(alpha1))
      do 1 alpha=alpha1,alpha2,dalpha
        call lin2to(c(1)+c(0)*cos(alpha),c(2)+c(0)*sin(alpha))
1     continue
      call lin2to(c(1)+c(0)*cos(alpha2),c(2)+c(0)*sin(alpha2))
      drawc=.true.
      return
      end
