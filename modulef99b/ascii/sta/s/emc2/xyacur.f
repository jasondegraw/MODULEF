      subroutine xyacur(i,ac,xx,yy)
      integer i    
      real ac,xx,yy
c
c    calcul le x,y sur l'element i a l'abscisse curviligne ac (0...1)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
 
      real dalpha,dx,dy
      integer ptt,n
      real xsp(0:mxpdef),ysp(0:mxpdef)
c      real xgen(maxgen),ygen(maxgen),densit,dlong,cumul,dd
c      integer long,nbgen
c      integer tgen(1:mxpdef)
      real acurv(16)
      integer nbacur
 
      if(bd(0,i).eq.arc)then
        dalpha=bd(5,i)*ac
        dx=bd(3,i)-bd(1,i)
        dy=bd(4,i)-bd(2,i)
        xx=bd(1,i)+dx*cos(dalpha)-dy*sin(dalpha)
        yy=bd(2,i)+dx*sin(dalpha)+dy*cos(dalpha)
      elseif(bd(0,i).eq.segmen)then
        dx=(bd(3,i)-bd(1,i))*ac
        dy=(bd(4,i)-bd(2,i))*ac
        xx=bd(1,i)+dx
        yy=bd(2,i)+dy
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
        if(n.lt.2)then
          xx=0.
          yy=0.
          return
        endif

        eps=1.e-5

cx        densit=1.
cx7       continue
cx        call genspl(xsp,ysp,n,eps,densit,xgen,ygen,maxgen
cx     +                                     ,nbgen,tgen)
cx        if(nbgen.eq.maxgen)then
cx          densit=densit/2.
cx          goto 7
cx        endif
cx        long=0.
cx        do 4 j=1,nbgen-1
cx         long=long+sqrt((xgen(j)-xgen(j+1))**2+(ygen(j)-ygen(j+1))**2)
cx4       continue
cx        dlong=long*ac
cx        indx=1
cxc       longueur sur generes
cx        cumul=0.
cx        long=dlong
cx6       continue
cx        dx=xgen(indx+1)-xgen(indx)
cx        dy=ygen(indx+1)-ygen(indx)
cx        dd=sqrt(dx**2+dy**2)
cx        if(cumul+dd.lt.long)then
cx          if(indx.lt.nbgen)then
cx            indx=indx+1
cx            cumul=cumul+dd
cx            goto 6
cx          endif
cx        endif
cx        xx=xgen(indx)+dx*abs(long-cumul)/dd
cx        yy=ygen(indx)+dy*abs(long-cumul)/dd

        nbacur=1
        acurv(nbacur)=ac
        call acursp (xsp,ysp,n,eps,acurv,nbacur,xx,yy)

      else
        xx=0.
        yy=0.
      endif
      end
