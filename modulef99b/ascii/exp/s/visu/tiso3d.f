      subroutine tiso3d (c,nu,nbs,nbe,eqpl,f,v,attv,nv,w,coupe,tiso
     +                  ,fill,contour,color,fv,nfv)
      integer nbs,nbe,nv,nu(4,nbe),attv(4,nv),color(nv),blanc,
     +        nfv,fv(2,nfv)
      real c(3,nbs),eqpl(4),f(nbs),v(nv),w(nbs)
      logical coupe,fill,contour
      external tiso
c     coupe les nbe tetraedres par le plan eqpl et trace les iso dans le plan de coupe
c     nbe : nombre de tetraedres
c     nbs : nombre de points
c     c : coordonnees des points
c     nu : 4 adresses des 4 sommets du tetraedre
c     f : valeurs aux 4 sommets du tetraedre
c     nv : nombre de valeurs
c     color : couleur pour chaque valeurs
c     v :   valeurs
c     w : tableau de travail
      external dicho
      integer dicho
c=======================================================================
      real aa,bb,cc,dd,wl(4),cl(3,4),fl(4),ci,cj,fmn,fmx
      integer km(4),kp(4),ns,ii41(4),ii42(4),i,j,ni,nj,ip,im,ie,icp,ic
      integer mn,mx,mn1,mx1
      data ii41,ii42/1,1,2,2,   1,2,2,1/

      call setcol(1.,1.,1.)
      call inqnco(blanc)
      if(blanc.eq.0) then
        call setcol(0.,0.,0.)
        call inqnco(blanc)
      endif
      aa=eqpl(1)
      bb=eqpl(2)
      cc=eqpl(3)
      dd=eqpl(4)
      do i=1,nbs ! puissance des nbs points
        w(i)=c(1,i)*aa+c(2,i)*bb+c(3,i)*cc+dd
      enddo
      do ie=1,nbe ! pour tous les tetraedres 
       im = 0
       ip = 0
       do i=1,4  ! pour les 4 sommets du tetraedre
        wl(i)=w(nu(i,ie))        ! puissance 
        if(wl(i).lt.0) then      ! deriere le plan de coupe 
          im = im + 1
          km(im)=i
        elseif(wl(i).gt.0) then  ! devant le plan de coupe 
          ip = ip + 1
          kp(ip)=i
        endif
        wl(i) = abs( wl(i) )
       enddo
       if(ip.eq.2.and.im.eq.2) then   ! 2 devant et 2 deriere
         ns = 4                       ! l'intersection est un quadrangle
         do icp=1,4
          i=km(ii41(icp))
          j=kp(ii42(icp))
          ci= wl(j) / (wl(i)+wl(j))
          cj= wl(i) / (wl(i)+wl(j))
          ni=nu(i,ie)
          nj=nu(j,ie)
          do ic=1,3
           cl(ic,icp) = c(ic,ni)*ci+c(ic,nj)*cj ! coordonnees des 4 points d'intersection
          enddo
          fl(icp) = f(ni)*ci + f(nj)*cj         ! 4 valeurs aux 4 points d'intersection
         enddo
         fmn=min(fl(1),fl(2),fl(3),fl(4))   ! extremas des valeurs 
         fmx=max(fl(1),fl(2),fl(3),fl(4))
       else
         if(ip.eq.1) then
           i = kp(1)
         elseif(im.eq.1) then
           i = km(1)
         else
           goto 100
         endif
         ni = nu(i,ie)
         ns = 0
         do j=1,4
          if(j.ne.i) then
            ns = ns +1
            nj = nu(j,ie)
            ci=wl(j)/(wl(i)+wl(j))
            cj=wl(i)/(wl(i)+wl(j))
            do ic=1,3
             cl(ic,ns) = c(ic,ni)*ci+c(ic,nj)*cj   ! coordonnees des 4 points d'intersection
            enddo
            fl(ns) = f(ni)*ci + f(nj)*cj           ! 4 valeurs aux 4 points d'intersection
          endif
         enddo
         fmn=min(fl(1),fl(2),fl(3))               ! extremas des valeurs 
         fmx=max(fl(1),fl(2),fl(3))
       endif
       if(nv.gt.0) then
         mn=dicho(v,nv,fmn)
         mx=dicho(v(mn),nv-mn+1,fmx)
         if(fill) then
           mn1 = max(mn -1,1)
           mx1 = min(mx +1,nv)
           call pois3d(cl,fl,3,ns,v(mn1),mn1,mx1,color(mn1))
         endif
         if(contour) then
           if(mx.ge.mn) then
             call tisop1 (cl,fl,3,ns,v(mn),attv(1,mn),mn,mx,tiso)
           endif
         endif
       endif
cx       call thick (0.01)
cx       call ligh3(0,0,blanc)
cx       call draw3(0)
       if(coupe) then
         call mov3to(cl(1,ns),cl(2,ns),cl(3,ns))
         do j=1,ns
          call lin3to(cl(1,j),cl(2,j),cl(3,j))
         enddo
       endif
100    continue
      enddo
      end
