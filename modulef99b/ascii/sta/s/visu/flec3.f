      subroutine flec3(x,y,z,uu,vv,ww,ttype,cfac,ccont)
      integer ttype,cfac,ccont
      real x,y,z,uu,vv,ww
c +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  but : tracer une fleche dans un espace 3d
c +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  entree :
c  ------
c     x,y,z : point d'aplication
c     u,v,w : vecteur directeur
c     ttype  : option de trace 
c                     <=3 --> tete+queue normale=1, conique=2, prismatique=3 
c                     >3  -->sans queue  normale=4, conique=5, prismatique=6 
c       si ttyp <0 on inverse le sens de la fleche
c +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  programmeur : ardeshir golgolab   inria aout-1987   
c        modif : saltel                    aout 1992
c +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c     
      real atang
      external atang
      integer typf
      real fldx,fldy,fnorme,pdep(3)
      real xx(3),yy(3),zz(3),u,v,w,cc
      real p3(3),q3(3),c1(3),c2(3),c3(3),c4(3)
      real xout1,yout1,xout2,yout2
      real pi
      parameter(pi=3.141592653)
c
c      
      u=uu
      v=vv
      w=ww
99    continue
      call posit3(x,y,z,xout1,yout1)
      call posit3(x+u,y+v,z+w,xout2,yout2)
      cc=sqrt((xout1-xout2)**2+(yout1-yout2)**2)
      if(cc .lt. 0.05)return ! si < 0.5 mm. return
cx      if(cc. gt. 1.)then
cx        cc=1./(1.2*cc)
cx        u=u*cc
cx        v=v*cc
cx        w=w*cc
cx        goto 99
cx      endif

      typf=abs(ttype)
      if(typf.le.3)then  ! trace la queue de la fleche
        call mov3to(x,y,z)
        call lin3of(u,v,w)
        pdep(1)=x+u
        pdep(2)=y+v
        pdep(3)=z+w
      else         !  fleche sans queue
        typf=typf-3
        pdep(1)=x
        pdep(2)=y
        pdep(3)=z
      endif
      fnorme = sqrt(u**2+v**2+w**2)
      if(typf.eq.1)then
        fldx=0.2
        fldy=0.04
      elseif(typf.eq.2)then
        fldx=0.3
        fldy=0.1
      elseif(typf.eq.3)then
        fldx=0.3
        fldy=0.1
      else
        fldx=0.2
        fldy=0.04
      endif
      call push
      if(ttype.lt.0)then  
        call symtri(1,1)   ! symetrie / origine
      endif
      call rot(2,-atang(w,sqrt(u**2+v**2)))
      call rot(3,atang(v,u))
      call trsl(pdep(1),pdep(2),pdep(3))
      call prepar
c     construction de la fleche sur l'axe ox

      p3(1) = 0.
      p3(2) = 0.
      p3(3) = 0.
c
      q3(1) = -fnorme*fldx
      q3(2) =  0.
      q3(3) =  0.
c
      c1(1) = -fnorme*fldx
      c1(2) =  fnorme*fldy
      c1(3) =  0.
c
      c2(1) = -fnorme*fldx
      c2(2) =  0.
      c2(3) =  fnorme*fldy
c
      c3(1) = -fnorme*fldx
      c3(2) = -fnorme*fldy
      c3(3) =  0.
c
      c4(1) = -fnorme*fldx
      c4(2) =  0.
      c4(3) = -fnorme*fldy
c
      goto(1,2,3)typf
    1 continue
c     p3,c2,c4
      xx(1)=p3(1)
      xx(2)=c2(1)
      xx(3)=c4(1)
      yy(1)=p3(2)
      yy(2)=c2(2)
      yy(3)=c4(2)
      zz(1)=p3(3)
      zz(2)=c2(3)
      zz(3)=c4(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
c     p3,c1,c3
      xx(1)=p3(1)
      xx(2)=c1(1)
      xx(3)=c3(1)
      yy(1)=p3(2)
      yy(2)=c1(2)
      yy(3)=c3(2)
      zz(1)=p3(3)
      zz(2)=c1(3)
      zz(3)=c3(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
      call pull
      return

    2 continue
c     p3,c1,c2
      xx(1)=p3(1)
      xx(2)=c1(1)
      xx(3)=c2(1)
      yy(1)=p3(2)
      yy(2)=c1(2)
      yy(3)=c2(2)
      zz(1)=p3(3)
      zz(2)=c1(3)
      zz(3)=c2(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
c     p3,c2,c3
      xx(1)=p3(1)
      xx(2)=c2(1)
      xx(3)=c3(1)
      yy(1)=p3(2)
      yy(2)=c2(2)
      yy(3)=c3(2)
      zz(1)=p3(3)
      zz(2)=c2(3)
      zz(3)=c3(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
c     p3,c3,c4
      xx(1)=p3(1)
      xx(2)=c3(1)
      xx(3)=c4(1)
      yy(1)=p3(2)
      yy(2)=c3(2)
      yy(3)=c4(2)
      zz(1)=p3(3)
      zz(2)=c3(3)
      zz(3)=c4(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
c     p3,c4,c1
      xx(1)=p3(1)
      xx(2)=c4(1)
      xx(3)=c1(1)
      yy(1)=p3(2)
      yy(2)=c4(2)
      yy(3)=c1(2)
      zz(1)=p3(3)
      zz(2)=c4(3)
      zz(3)=c1(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
      call pull
      return

    3 continue
c     p3,c2,c4
      xx(1)=p3(1)
      xx(2)=c2(1)
      xx(3)=c4(1)
      yy(1)=p3(2)
      yy(2)=c2(2)
      yy(3)=c4(2)
      zz(1)=p3(3)
      zz(2)=c2(3)
      zz(3)=c4(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
c     p3,c1,c3
      xx(1)=p3(1)
      xx(2)=c1(1)
      xx(3)=c3(1)
      yy(1)=p3(2)
      yy(2)=c1(2)
      yy(3)=c3(2)
      zz(1)=p3(3)
      zz(2)=c1(3)
      zz(3)=c3(3)
      call poly3f(xx,yy,zz,3,cfac,ccont,2)
      call pull
      end
