      real function proche(type,xx,yy,iadr)
      integer type,iadr
      real xx,yy
c
c     iadr adresse dans bd de l'element de type type le plus
c         proche de xx,yy
c         si type=qlconq on recherche pour tout les types
c              (selon les applications) et on renvoie type
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      real dtp1xx,dtp1sp
      external dtp1xx,dtp1sp
c
      integer indx,tty,ptbdxx,pt
      real dist2,p1(0:3)
 
      ptbdxx = ptbd
      if(appli.eq.apli3) ptbdxx = finbd3
      if(type.eq.qlconq)then
        proche=infini
        dist2=infini
        p1(0)=0.
        p1(1)=xx
        p1(2)=yy
        tty = nil
        iadr=nil
        do 2 indx = 1 , ptbdxx
          if(bd(0,indx).eq.point
     +      .and.appli.ne.apli3)then
            dist2=sqrt((xx-bd(1,indx))**2+(yy-bd(2,indx))**2)
            tty=p
          elseif(bd(0,indx).eq.droite
     +      .and.appli.ne.apli2.and.appli.ne.apli3)then
            dist2=abs(bd(1,indx)*xx + bd(2,indx)*yy + bd(3,indx))
            tty=d
          elseif(bd(0,indx).gt.0.
     +      .and.appli.ne.apli2.and.appli.ne.apli3)then
            dist2=sqrt((xx-bd(1,indx))**2+(yy-bd(2,indx))**2)-bd(0,indx)
            dist2=abs(dist2)
            tty=c
          elseif(bd(0,indx).eq.arc)then
            dist2=dtp1xx(p1,bd(0,indx))
            tty=a
          elseif(bd(0,indx).eq.segmen)then
            dist2=dtp1xx(p1,bd(0,indx))
            tty=s
          elseif(bd(0,indx).eq.spline)then
            dist2=dtp1sp(p1,indx,pt)
            tty=spl
          endif
          if(dist2.lt.proche)then
            type=tty
            iadr=indx
            proche=dist2
          endif
2       continue
c        print*,'proche: a trouve l''element de type',type
c     +        ,' a l''adresse',iadr
        return
      endif
      proche=infini
      dist2=infini
      p1(0)=0.
      p1(1)=xx
      p1(2)=yy
      iadr=nil
      do 1 indx = 1 , ptbdxx
        if(type.eq.p)then
          if(bd(0,indx).eq.point)then
            dist2=sqrt((xx-bd(1,indx))**2+(yy-bd(2,indx))**2)
          endif
        elseif(type.eq.d)then
          if(bd(0,indx).eq.droite)then
            dist2=abs(bd(1,indx)*xx + bd(2,indx)*yy + bd(3,indx))
          endif
        elseif(type.eq.c)then
          if(bd(0,indx).gt.0.)then
            dist2=sqrt((xx-bd(1,indx))**2+(yy-bd(2,indx))**2)-bd(0,indx)
            dist2=abs(dist2)
          endif
        elseif(type.eq.a)then
          if(bd(0,indx).eq.arc)then
            dist2=dtp1xx(p1,bd(0,indx))
          endif
        elseif(type.eq.s)then
          if(bd(0,indx).eq.segmen)then
            dist2=dtp1xx(p1,bd(0,indx))
          endif
        elseif(type.eq.spl)then
          if(bd(0,indx).eq.spline)then
c            print*,'proche: spline bd(0,indx)=',bd(0,indx)
            dist2=dtp1sp(p1,indx,pt)
c            print*,'proche spline: dist2=',dist2,' indx=',indx
c     +            ,' nb=',bd(1,indx)
          endif
        endif
        if(dist2.lt.proche)then
          iadr=indx
          proche=dist2
        endif
1     continue
c       if(proche.eq.infini)then
c         call scrtch('proche: pas d''element de ce type')
c       else
c         print*,'proche: a trouve l''element a l''adresse',iadr
c         print*,'proche: le type de l''element est:',type
c       endif
      return
      end
