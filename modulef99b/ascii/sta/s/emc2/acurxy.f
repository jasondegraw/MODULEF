      real function acurxy (i,xx,yy,xxx,yyy)
      integer i    
      real ac,xx,yy,xxx,yyy
c
c   le xx,yy est projete sur  l'element i (xxx,yyy) a l'abscisse curvili
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
 
      real dalpha,dx,dy,dxx,dyy,ang,ang1,ang2
      integer j,ptt,n,nbgen,k
      real densit,long
     +    ,xgen(maxgen),ygen(maxgen),xsp(0:mxpdef),ysp(0:mxpdef)
      integer tgen(1:mxpdef)
      real atang2
      external atang2
      xxx=xx
      yyy=yy
      acurxy=0.
c      print *,'acurxy ',i,xx,yy
      if(i.le.0.or.i.gt.finbd3) return
      if(bd(0,i).eq.arc)then
        dx=bd(3,i)-bd(1,i)
        dy=bd(4,i)-bd(2,i)
        dxx = xx-bd(1,i)
        dyy = yy-bd(2,i)
        ang1=atang2(dyy,dxx)
        ang2=atang2(dy,dx)
        ang=mod(ang1-ang2+2*pi,2.*pi)
        if(bd(5,i).lt.0)then
          acurxy=ang-2.*pi
        else
          acurxy=ang
        endif
        acurxy = min(1.,max(0.,ang/bd(5,i)))
        dalpha=bd(5,i)*acurxy
        xxx=bd(1,i)+dx*cos(dalpha)-dy*sin(dalpha)
        yyy=bd(2,i)+dx*sin(dalpha)+dy*cos(dalpha)
c        print *,'acurxy arc ',i,xx,yy,xxx,yyy,acurxy
      elseif(bd(0,i).eq.segmen)then
        dx=bd(3,i)-bd(1,i)
        dy=bd(4,i)-bd(2,i)
        dxx = xx-bd(1,i)
        dyy = yy-bd(2,i)
        acurxy = min(1.,max(0., (dxx*dx+dyy*dy) / (dx**2+dy**2) ))
        xxx = bd(1,i) + dx * acurxy
        yyy = bd(2,i) + dy * acurxy
c        print *,'acurxy seg:',i,xx,yy,xxx,yyy,acurxy
      elseif(bd(0,i).eq.spline)then
        ptt=bd(2,i)
        n=0
3       continue
        if(ptt.ne.nil)then
          n=n+1
          if(n.le.mxpdef)then
            xsp(n)=bd(1,car(ptt))
            ysp(n)=bd(2,car(ptt))
            ptt=cdr(ptt)
            goto 3
          endif
        endif
        densit=1.
        if(n.lt.2)then
          xx=0.
          yy=0.
          return
        endif
        call genspl(xsp,ysp,n,eps,densit,xgen,ygen,maxgen
     +                                     ,nbgen,tgen)
        long=0.
        k = 1
        ac = 0
        dx = (xx-xgen(1))**2 + (yy - ygen(1))**2
        do 4 j=1,nbgen-1
         long=long+sqrt((xgen(j)-xgen(j+1))**2+(ygen(j)-ygen(j+1))**2)
         dxx  = (xx-xgen(j+1))**2 + (yy - ygen(j+1))**2
         if(dxx.lt.dx) then
          ac = long
          k = j+1
          dx = dxx
         endif
4       continue
        acurxy = ac/long
        xxx = xgen(k)
        yyy = ygen(k)
        dxx = xx-xgen(k)
        dyy = yy-ygen(k)
        if (k.gt.1) then
          dx=xgen(k-1)-xgen(k)
          dy=ygen(k-1)-ygen(k)
          ac = (dxx*dx+dyy*dy) / (dx**2+dy**2)
          if(ac.gt.0 .and. ac.le. 1) then
            xxx = xxx + ac * dx
            yyy = yyy + ac * dy
            acurxy = acurxy - long*ac
            return
          endif
        endif
        if(k.lt.nbgen) then
          dx=xgen(k+1)-xgen(k)
          dy=ygen(k+1)-ygen(k)
          ac = (dxx*dx+dyy*dy) / (dx**2+dy**2)
          if(ac.gt.0 .and. ac.le. 1) then
            xxx = xxx + ac * dx
            yyy = yyy + ac * dy
            acurxy = acurxy + long*ac
            return
          endif
        endif
      endif
      end
