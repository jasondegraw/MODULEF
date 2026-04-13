      subroutine mshtri (ccr,cc,nsb,ttri,nnu,trfri,iop,err)
      integer nsb,cc(1:2,1:nsb),ttri(1:nsb),nnu(1:nsb),iop,err
      real ccr(1:2,1:nsb),trfri(4)
c
      integer iii,ic,xx,ip,i,j,jc,k,trik,tri3,det,ierr
      real aa1,aa2,xmin,xmax,ymin,ymax,xx1,xx2,yy1,yy2,dxx
      real precis
      parameter (precis=2**15-1)
      integer devic
      
      ierr = 0
      iii=1
      xmin=ccr(1,1)
      ymin=ccr(2,1)
      xmax=ccr(1,1)
      ymax=ccr(2,1)
      do 10 ic=1,nsb
       xmin=min(ccr(1,ic),xmin)
       ymin=min(ccr(2,ic),ymin)
       xmax=max(ccr(1,ic),xmax)
       ymax=max(ccr(2,ic),ymax)
       ttri(ic)=ic
       if(ccr(1,ic).lt.ccr(1,iii)) then
        iii=ic
       endif
10    continue
      aa1 = precis/(xmax-xmin)
      aa2 = precis/(ymax-ymin)
      aa1 = min(aa1,aa2)
      aa2 = aa1*(ccr(2,iii)-ymin)
      trfri(1)=  aa1
      trfri(2) = ccr(1,iii)
      trfri(3) = ymin
      trfri(4) = aa2
      do 20 ic=1,nsb
       cc(1,ic) = nint(aa1*(ccr(1,ic)-ccr(1,iii)))
       cc(2,ic) = nint(aa1*(ccr(2,ic)-ymin)-aa2)
       nnu(ic)= cc(1,ic)**2 + cc(2,ic)**2
20    continue
      if(iop.ge.10) then
c fentr2 : taille du dessin en cm
c--------------------------------
       call inqfnt (xx1,xx2,yy1,yy2)
c       call szscrn (xx1,xx2,yy1,yy2)
       dxx = min(xx2-xx1,yy2-yy1)
       call fentr2(xx1,xx1+dxx,yy1,yy1+dxx)
c       print*,'fnte =',xx1,xx2,yy1,yy2,' fnts =',xx1,xx1+dxx,yy1,yy1+dx
       call masqu2(-.01*precis      ,    1.01*precis
     +            ,-.01*precis-aa2  ,    1.01*precis-aa2 )
c       print*,'msq =',-.01*precis      ,    1.01*precis
c     &            ,-.01*precis-aa2  ,    1.01*precis-aa2
      endif
c----------------------------------------------------------
      if(nsb.gt.1) call mshtr1 (nnu,ttri,nsb)
      ip = 1
      xx=nnu(ip)
      do 30 jc=1,nsb
       if(nnu(jc).gt.xx)then
        if(jc-ip.gt.1) call mshtr1 (nnu(ip),ttri(ip),jc-ip)
        do 25 i=ip,jc-2
         if(nnu(i).eq.nnu(i+1)) then
          ierr=ierr+1
          print *,' ERROR les points ',ttri(i),ttri(i+1),' sont egaux',
     +  ccr(1,ttri(i)),ccr(2,ttri(i)), ccr(1,ttri(i+1)),ccr(2,ttri(i+1))
         endif
25       continue
        xx=nnu(jc)
        ip=jc
       endif
       ic=ttri(jc)
       nnu(jc)=cc(2,ic)
30    continue
      if(nsb-ip.gt.1) call mshtr1 (nnu(ip),ttri(ip),nsb-ip)
      do 35 i=ip,jc-2
       if(nnu(i).eq.nnu(i+1)) then
        ierr=ierr+1
        print *,' ERROR les points ',ttri(i),ttri(i+1),' sont egaux',
     +  ccr(1,ttri(i)),ccr(2,ttri(i)), ccr(1,ttri(i+1)),ccr(2,ttri(i+1))
       endif
35    continue
      if(ierr.ne.0) then
       err = 2
       print *,' fatal ERROR mshtri:il y a des points confondus'
       return
      endif
      k=2
50    continue
      if(k.le.nsb) then
        k=k+1
        det = cc(1,ttri(2))*cc(2,ttri(k)) - cc(2,ttri(2))*cc(1,ttri(k))
        if(det.eq.0) goto 50
      else
        print *,'fatal ERROR mshtri tous les points sont alignes'
        print *,'ttri =',(ttri(k),k=1,nsb)
        err = 3
        devic=0
        call enddev(devic)
        stop 'FATAL ERROR'
      endif
c     k est le premier point non aligne
      trik = ttri(k)
      do 60 j=k-1,3,-1
        ttri(j+1)=ttri(j)
60    continue
      ttri(3)=trik
      if(det.lt.0) then
c       on inverse les  points 2 3 tries
        tri3=ttri(3)
        ttri(3)=ttri(2)
        ttri(2)=tri3
      endif
      end
