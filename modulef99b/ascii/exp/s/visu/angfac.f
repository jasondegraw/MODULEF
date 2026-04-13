      real function angfac(coord,nbs,p,pp)
      integer nbs
      real coord(3,nbs)
      integer pp(3),p(3)
c     renvoie l'angle entre le triangle p et le triangle pp
c ======================================================================
      real v1(3),v2(3),w1(3),w2(3),vv(3),ww(3),d1,d2,dd1,dd2
      integer k
       
      do k=1,3  
        v1(k)=coord(k,p(2))-coord(k,p(1))
        v2(k)=coord(k,p(3))-coord(k,p(1))
        w1(k)=coord(k,pp(2))-coord(k,pp(1))
        w2(k)=coord(k,pp(3))-coord(k,pp(1))
      enddo
      d1=sqrt(v1(1)*v1(1)+v1(2)*v1(2)+v1(3)*v1(3))
      d2=sqrt(v2(1)*v2(1)+v2(2)*v2(2)+v2(3)*v2(3))
      dd1=sqrt(w1(1)*w1(1)+w1(2)*w1(2)+w1(3)*w1(3))
      dd2=sqrt(w2(1)*w2(1)+w2(2)*w2(2)+w2(3)*w2(3))
      do k=1,3   ! normalisation des vecteurs 
        if(d1.gt.0.)v1(k)=v1(k)/d1
        if(d2.gt.0.)v2(k)=v2(k)/d2
        if(dd1.gt.0.)w1(k)=w1(k)/dd1
        if(dd2.gt.0.)w2(k)=w2(k)/dd2
      enddo
c     les 2 normales
      call prdvct(v1,v2,vv)
      d1=sqrt(vv(1)*vv(1)+vv(2)*vv(2)+vv(3)*vv(3))
      call prdvct(w1,w2,ww)
      d2=sqrt(ww(1)*ww(1)+ww(2)*ww(2)+ww(3)*ww(3))
      do k=1,3   ! normalisation des vecteurs 
        if(d1.gt.0.)vv(k)=vv(k)/d1
        if(d2.gt.0.)ww(k)=ww(k)/d2
      enddo
c     angle entre les normales
      angfac=1.-(vv(1)*ww(1)+vv(2)*ww(2)+vv(3)*ww(3))**2
      if(angfac.gt.0.)then
        angfac=sqrt(angfac)
      else
        angfac=0.
      endif
      end
