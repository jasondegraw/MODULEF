      subroutine critictet(p1,p2,p3,p4,v1,v2,v3,v4,dim,outfil
     +    ,typ,pt,vp1,vp2,vp3,r1,r2,r3,maxnbp)
      integer dim,outfil,maxnbp
      character*2 typ
      real p1(dim),p2(dim),p3(dim),p4(dim)
      real v1(dim),v2(dim),v3(dim),v4(dim),pt(dim)
      real vp1(dim),vp2(dim),vp3(dim),r1,r2,r3
c     p1,p2,p3,p4 sommets du tetraedre
c     v1,v2,v3,v4 vecteurs aux sommets du tetraedre
      external intet
      logical intet

      real v(3,4),det
      real i1,i2,i3,perimetre,mvp1,mvp2,mvp3
      double precision a(4),r(3),b0(4,4)
      integer k,l,n,nbnul
      logical in,nul1,nul2,nul3,nul4

      typ='00'    !   n'est pas un point critique
      call cfbary4(p1,p2,p3,p4,b0)
      do k=1,3
        do l=1,4
          v(k,l)=b0(1,l)*v1(k)+b0(2,l)*v2(k)+b0(3,l)*v3(k)+b0(4,l)*v4(k)
        enddo
      enddo

      nul1=.true.
      nul2=.true.
      nul3=.true.
      nul4=.true.
      do k=1,3
        nul1=nul1.and.v1(k).eq.0.
        nul2=nul2.and.v2(k).eq.0.
        nul3=nul3.and.v3(k).eq.0.
        nul4=nul4.and.v4(k).eq.0.
      enddo
      nbnul=0
      if(nul1)nbnul=nbnul+1
      if(nul2)nbnul=nbnul+1
      if(nul3)nbnul=nbnul+1
      if(nul4)nbnul=nbnul+1
      if(nbnul.gt.2)then  ! on accepte 2 vecteurs nuls
c       il y a des vitesses nulles sur les sommets, sont ils sur la frontiere?
c       si vitesse nulle sur la frontiere
        return
      endif

c     on a les equa diff en 3D:
c     dP/dx = v11 x + v12 y + v13 z + v14
c     dP/dy = v21 x + v22 y + v23 z + v24
c     dP/dz = v31 x + v32 y + v33 z + v34
c     on recherche un point x,y,z  dans le tetraedre tel que 
c     dP/dx=0 et dP/dy=0 et dP/dz=0


c      Det=  v11*v22*v33-v11*v23*v32-v21*v12*v33
c           +v21*v13*v32+v31*v12*v23-v31*v13*v22
      det=v(1,1)*v(2,2)*v(3,3)-v(1,1)*v(2,3)*v(3,2)-v(2,1)*v(1,2)*v(3,3)
     +   +v(2,1)*v(1,3)*v(3,2)+v(3,1)*v(1,2)*v(2,3)-v(3,1)*v(1,3)*v(2,2)
      if( det.ne.0.)then   ! c'est un point critique
        pt(1) = ( v(1,3)*v(3,4)*v(2,2)-v(1,3)*v(3,2)*v(2,4)
     +           +v(3,3)*v(1,2)*v(2,4)-v(3,4)*v(2,3)*v(1,2)
     +           +v(3,2)*v(2,3)*v(1,4)-v(3,3)*v(1,4)*v(2,2)) /det

        pt(2) = -( v(2,1)*v(1,3)*v(3,4)-v(3,3)*v(2,1)*v(1,4)
     +            +v(3,3)*v(1,1)*v(2,4)-v(1,1)*v(2,3)*v(3,4)
     +            -v(1,3)*v(3,1)*v(2,4)+v(2,3)*v(3,1)*v(1,4))/det

        pt(3) = (-v(3,1)*v(1,2)*v(2,4)+v(3,1)*v(1,4)*v(2,2)
     +           -v(3,2)*v(2,1)*v(1,4)+v(3,2)*v(1,1)*v(2,4)
     +           -v(3,4)*v(1,1)*v(2,2)+v(3,4)*v(2,1)*v(1,2))/det

        in=intet(p1,p2,p3,p4,pt)
        if(in)then
          perimetre=
     +      sqrt((p1(1)-p2(1))**2+(p1(2)-p2(2))**2+(p1(3)-p2(3))**2)
     +     +sqrt((p2(1)-p3(1))**2+(p2(2)-p3(2))**2+(p2(3)-p3(3))**2)
     +     +sqrt((p3(1)-p1(1))**2+(p3(2)-p1(2))**2+(p3(3)-p1(3))**2)
     +     +sqrt((p4(1)-p1(1))**2+(p4(2)-p1(2))**2+(p4(3)-p1(3))**2)
     +     +sqrt((p4(1)-p2(1))**2+(p4(2)-p2(2))**2+(p4(3)-p2(3))**2)
     +     +sqrt((p4(1)-p3(1))**2+(p4(2)-p3(2))**2+(p4(3)-p3(3))**2)
c         classification du point critique:  valeur prope du jacobien
c          J=  | v11  v12 v13 |
c              | v21  v22 v23 |
c              | v31  v32 v33 |
c         valeurs propres  --> equation du 3ieme degre 
c              | v11-l   v12   v13   | 
c              | v21    v22-l  v23   |  =0
c              | v31    v32    v33-l |
c
c         a3*l**3  + a2*l**2 + a1*l +a0 =0
c
c          -l**3
c          +(V(1,1)+V(2,2)+V(3,3)) *l**2
c          +(V(2,1)*V(1,2)-V(1,1)*V(3,3)+V(3,1)*V(1,3)-V(2,2)*V(3,3)
c             -V(1,1)*V(2,2)+V(2,3)*V(3,2)) *l
c          +V(1,1)*V(2,2)*V(3,3)-V(3,1)*V(1,3)*V(2,2)-V(2,1)*V(1,2)*V(3,3)
c          -V(1,1)*V(2,3)*V(3,2)+V(3,1)*V(1,2)*V(2,3)+V(2,1)*V(1,3)*V(3,2)
c          =0
c         avec:
c           a3=-1
c           a2=V(1,1)+V(2,2)+V(3,3)
c           a1=V(2,1)*V(1,2)-V(1,1)*V(3,3)+V(3,1)*V(1,3)-V(2,2)*V(3,3)
c             -V(1,1)*V(2,2)+V(2,3)*V(3,2)
c           a0=V(1,1)*V(2,2)*V(3,3)-V(3,1)*V(1,3)*V(2,2)
c             -V(2,1)*V(1,2)*V(3,3)-V(1,1)*V(2,3)*V(3,2)
c             +V(3,1)*V(1,2)*V(2,3)+V(2,1)*V(1,3)*V(3,2)
c       
          a(4)=-1
          a(3)=V(1,1)+V(2,2)+V(3,3)
          a(2)=V(2,1)*V(1,2)-V(1,1)*V(3,3)
     +      +V(3,1)*V(1,3)-V(2,2)*V(3,3)
     +      -V(1,1)*V(2,2)+V(2,3)*V(3,2)
          a(1)=V(1,1)*V(2,2)*V(3,3)-V(3,1)*V(1,3)*V(2,2)
     +      -V(2,1)*V(1,2)*V(3,3)-V(1,1)*V(2,3)*V(3,2)
     +      +V(3,1)*V(1,2)*V(2,3)+V(2,1)*V(1,3)*V(3,2)

c         resolution de l'equation du troisieme degre
          call pa03ad(a,r,n)
          i1=0
          i2=0
          i3=0
          if(n.eq.3)then  ! 3 racines reeles
            r1=r(1)
            r2=r(2)
            r3=r(3)
          elseif(n.eq.2)then
            r1=r(1)
            r2=r(2)
            r3=0.
            i3=r(3)
          elseif(n.eq.1)then
           r1=r(1)
           r2=r(2)
           i2=r(3)
           r3=r(2)
           i3=-r(3)
          endif
c         CLASSIFICATION
          if(r1.eq.0. .and.r2.eq.0. .and.r3.eq.0.
     +    .and. (i1.ne.0..or.i2.ne.0..or.i3.ne.0.))then
c           point centre
            typ='PC'
          elseif(   r1.gt.0.
     +    .and.(i1.eq.0..and.i2.ne.0..and.i3.ne.0.))then
c           foyer repulseur
            typ='Fr'
          elseif(r1.lt.0.
     +    .and. (i1.eq.0..and.i2.ne.0..and.i3.ne.0.))then
c           foyer attracteur
            typ='Fa'
          elseif(r1.gt.0..and.r2.gt.0..and.r3.gt.0.
     +      .and.i1.eq.0..and.i2.eq.0..and.i3.eq.0.)then
c           noeud repulseur
            typ='Nr'
          elseif(r1.lt.0..and.r2.lt.0..and.r3.lt.0.
     +      .and.i1.eq.0..and.i2.eq.0..and.i3.eq.0.)then
c           noeud attracteur
            typ='Na'
          elseif(r3*r1.lt.0..or.r3*r2.lt.0.
     +      .and.i1.eq.0..and.i2.eq.0..and.i3.eq.0.)then
c           point selle
            typ='PS'
c           vecteurs propres
            call eigvct3(v,r1,r2,r3,vp1,vp2,vp3)
            mvp1=sqrt(vp1(1)**2+vp1(2)**2+vp1(3)**2)
            mvp2=sqrt(vp2(1)**2+vp2(2)**2+vp2(3)**2)
            mvp3=sqrt(vp3(1)**2+vp3(2)**2+vp3(3)**2)
            do k=1,dim
              if(mvp1.ne.0.)then
                vp1(k)=vp1(k)*perimetre/(6.*maxnbp*mvp1)
              endif
              if(mvp2.ne.0.)then
                vp2(k)=vp2(k)*perimetre/(6.*maxnbp*mvp2)
              endif
              if(mvp3.ne.0.)then
                vp3(k)=vp3(k)*perimetre/(6.*maxnbp*mvp3)
              endif
            enddo
          else
            call instxt(outfil,' POINT 3D NON CLASSIFIE ?... ')         #FR
c           call instxt(outfil,' POINT 3D UNCLASSIFIED ?... ')          #GB
            call afftxt(outfil)
            typ='??'
            print*,' POINT 3D NON CLASSIFIE ?... '
            print*,'   r1=',r1,' i1=',i1
            print*,'   r2=',r2,' i2=',i2
            print*,'   r3=',r3,' i3=',i3
            print*,'   det=',det
            print*,'   v11,v12,v13=',v(1,1),v(1,2),v(1,3)
            print*,'   v21,v22,v23=',v(2,1),v(2,2),v(2,3)
            print*,'   v31,v32,v33=',v(3,1),v(3,2),v(3,3)
          endif
        endif
      endif
      end
