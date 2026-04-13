      subroutine qboite
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     calcul la boite de travail et le eps
c
      real xmin,xmax,ymin,ymax,fx,fy,dx,dy,fxm,fym
      integer i,imax
 
      xmin=infini
      xmax=-infini
      ymin=infini
      ymax=-infini
      if(appli.eq.const)then
        imax=ptbd
      elseif(appli.eq.apli2)then
        imax=finbd
      elseif(appli.eq.apli3)then
        imax=finbd3
      else
        imax=max(ptbd,finbd,finbd3)
c        print*,'qboite: appli=',appli
      endif
      do 1 i=1,imax
        if(bd(0,i).eq.point)then
c         point
          xmin=min(xmin,bd(1,i))
          xmax=max(xmax,bd(1,i))
          ymin=min(ymin,bd(2,i))
          ymax=max(ymax,bd(2,i))
        elseif(bd(0,i).eq.segmen)then
           xmin=min(xmin,bd(1,i),bd(3,i))
           xmax=max(xmax,bd(1,i),bd(3,i))
           ymin=min(ymin,bd(2,i),bd(4,i))
           ymax=max(ymax,bd(2,i),bd(4,i))
        elseif(bd(0,i).eq.arc)then
           dx=bd(3,i)-bd(1,i)
           dy=bd(4,i)-bd(2,i)
           fx=bd(1,i)+dx*cos(bd(5,i)) - dy*sin(bd(5,i))
           fy=bd(2,i)+dx*sin(bd(5,i)) + dy*cos(bd(5,i))
           fxm=bd(1,i)+dx*cos(bd(5,i)*0.5) - dy*sin(bd(5,i)*0.5)
           fym=bd(2,i)+dx*sin(bd(5,i)*0.5) + dy*cos(bd(5,i)*0.5)
           xmin=min(xmin,bd(1,i),bd(3,i),fx,fxm)
           xmax=max(xmax,bd(1,i),bd(3,i),fx,fxm)
           ymin=min(ymin,bd(2,i),bd(4,i),fy,fym)
           ymax=max(ymax,bd(2,i),bd(4,i),fy,fym)
        endif
1     continue
      if(    xmax.eq.-infini.or.xmin.eq.infini
     +   .or.ymax.eq.-infini.or.ymin.eq.infini)then
         xmin=masque(1)
         xmax=masque(2)
         ymin=masque(3)
         ymax=masque(4)
      endif
      boite(1)=xmax-xmin
      boite(2)=ymax-ymin
      boite(3)=xmin
      boite(4)=ymin
      eps=epsilo*max(boite(1),boite(2))
      return
      end
