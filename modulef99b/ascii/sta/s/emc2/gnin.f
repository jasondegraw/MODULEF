      subroutine gnin(cc,xc,yc,nbnod,res)
      integer nbnod
      real cc(0:5),xc(nbnod),yc(nbnod),res
c
c     genere les points intermediaire de l'element cc(0:5)
c     dans xc,yc  avec la raison res (il ne genere pas les points extrem
c       peut modifier nbnod.....
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer nbacur
      parameter (nbacur=100)
      real acurv(100)
      real dalpha,rap,dd,dx,dy,xx,yy
      integer j,i
      integer ptt,n,nbgen,indx
      real densit,dlong,long,xsp(0:mxpdef),ysp(0:mxpdef)
c     +    ,xgen(maxgen),ygen(maxgen),cumul
c      integer tgen(1:mxpdef)
 
      if(cc(0).eq.arc)then
        if(nbnod.gt.2)then
          if(res.eq.1.)then
            dalpha=cc(5)/(nbnod-1)
          else
            rap=(res-1.)/((res**(nbnod-1))-1.)
            dalpha=cc(5)*rap
          endif
          dd=0.
          dx=cc(3)-cc(1)
          dy=cc(4)-cc(2)
          do 31 j=1,min(nbnod-2,mxnode)
            dd=dd+dalpha
            xc(j)=cc(1)+dx*cos(dd)-dy*sin(dd)
            yc(j)=cc(2)+dx*sin(dd)+dy*cos(dd)
            dalpha=dalpha*res
31        continue
        endif
      elseif(cc(0).eq.segmen)then
        if(nbnod.gt.2)then
          if(res.eq.1.)then
            dx=(cc(3)-cc(1))/(nbnod-1)
            dy=(cc(4)-cc(2))/(nbnod-1)
          else
            rap=(res-1.)
     +        /((res**(nbnod-1))-1.)
            dx=(cc(3)-cc(1))*rap
            dy=(cc(4)-cc(2))*rap
          endif
          xx=cc(1)
          yy=cc(2)
          do 1 i=1,min(nbnod-2,mxnode)
            xx=xx+dx
            yy=yy+dy
            xc(i)=xx
            yc(i)=yy
            dx=dx*res
            dy=dy*res
1         continue
        endif
      elseif(cc(0).eq.spline)then
        ptt=cc(2)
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
        eps=1.e-5
cx7       continue
cx        call genspl(xsp,ysp,n,eps,densit,xgen,ygen,maxgen
cx     +                                     ,nbgen,tgen)
cxc        print*,'gninsp:densit=',densit,' nbgen=',nbgen
cx        if(nbgen.eq.maxgen)then
cx          densit=densit/2.
cx          goto 7
cx        endif
        if(nbnod.gt.2)then
cx          long=0.
cx          do 4 i=1,nbgen-1
cx           long=long+sqrt((xgen(i)-xgen(i+1))**2+(ygen(i)-ygen(i+1))**
cx4         continue
          long=1.
          if(res.eq.1.)then
            dlong=long/(nbnod-1)
          else
            rap=(res-1.)/((res**(nbnod-1))-1.)
            dlong=long*rap
          endif
cx          indx=1
cxc         longueur sur intermediaires
          long=0.
cxc         longueur sur generes
cx          cumul=0.
cx          do 5 i=1,min(nbnod-2,mxnode)
cx            long=long+dlong
cx6           continue
cx            dx=xgen(indx+1)-xgen(indx)
cx            dy=ygen(indx+1)-ygen(indx)
cx            dd=sqrt(dx**2+dy**2)
cx            if(cumul+dd.lt.long)then
cx              if(indx.lt.nbgen)then
cx                indx=indx+1
cx                cumul=cumul+dd
cx                goto 6
cx              endif
cx            endif
cx            xc(i)=xgen(indx)+dx*abs(long-cumul)/dd
cx            yc(i)=ygen(indx)+dy*abs(long-cumul)/dd
cx            dlong=dlong*res
cx5         continue
cx        endif
        indx=1
100     continue
        nbgen = min(nbacur,nbnod-2-indx+1)
        if(nbgen.gt.0) then
         do 90 i=1,nbgen
          long=long+dlong
          acurv(i)=long
          dlong=dlong*res
90       continue         
         if(indx+nbgen.gt.nbnod)then
           call scrtch('ERREUR GNIN: trop de points')
           return
         endif
         call acursp (xsp,ysp,n,eps,acurv,nbgen,xc(indx),yc(indx))
         indx = indx + nbgen
         goto 100
        endif
      endif
      else
        nbnod=0
      endif
      end
