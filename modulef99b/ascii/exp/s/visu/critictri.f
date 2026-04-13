      subroutine critictri(p1,p2,p3,v1,v2,v3,t1,t2,t3
     +    ,typ,pt,vp1,vp2,r1,r2,maxnbp,dim,trac,isi,ddmin)
      integer maxnbp,dim,trac,isi
      character*2 typ
      real p1(2),p2(2),p3(2)
      real v1(2),v2(2),v3(2),pt(2)
      real t1(dim*dim),t2(dim*dim),t3(dim*dim)
      real vp1(2),vp2(2),r1,r2,ddmin(4)
c     p1,p2,p3 sommets du triangle
c     v1,v2,v3 vecteurs aux sommets du triangle
      external intri
      logical intri
      include 'td2d.ins'
c=====================================================
      double precision vv(2,3),det,delta,a1,a0,i1,i2,rr1,rr2,b0(3,3)
      real tt(4,3)
      real mvp1,mvp2,perimetre
      integer k,l
      logical in

      typ='00'    !   n'est pas un point critique
      call cfbary3(p1,p2,p3,b0)
      if(trac.eq.vecteur)then
        do k=1,2
          do l=1,3
            vv(k,l)=b0(1,l)*v1(k) +b0(2,l)*v2(k) +b0(3,l)*v3(k)
          enddo
        enddo
      else  ! tenseur non implemente
c        print*,'CRITICTRI TENSEUR NON IMPLEMENTE'

c       essai de recherche de 2 valeurs propres identiques
c            b=0
c            d=a
        do k=1,dim*dim
          do l=1,3
            tt(k,l)=b0(1,l)*t1(k) +b0(2,l)*t2(k) +b0(3,l)*t3(k)
          enddo
        enddo
        do l=1,3
          if(isi.eq.1)then
            vv(1,l)=tt(1,l)-tt(4,l)    ! 2 valeurs propres identiques
          else
            vv(1,l)=tt(4,l)-tt(1,l)
          endif
          vv(2,l)=tt(2,l)
        enddo  
        
      endif

c     on a les equa diff en 2D:
c     dP/dx = v11 x + v12 y + v13
c     dP/dy = v21 x + v22 y + v23
c     on recherche un point x,y dans le triangle tel que 
c     dP/dx=0 et dP/dy=0 

c     Det =  v11 v22 - v21 v12
c     x = (v12 v23 - v13 v22) / Det
c     y = (v21 v13 - v11 v23) / Det
      det= vv(1,1)*vv(2,2)-vv(2,1)*vv(1,2)
      if( det.ne.0.d00)then
        pt(1)=(vv(1,2)*vv(2,3)-vv(1,3)*vv(2,2))/det
        pt(2)=(vv(2,1)*vv(1,3)-vv(1,1)*vv(2,3))/det
        in=intri(p1,p2,p3,pt,2)
        if(in)then
          perimetre=sqrt((p1(1)-p2(1))**2+(p1(2)-p2(2))**2)
     +             +sqrt((p2(1)-p3(1))**2+(p2(2)-p3(2))**2)
     +             +sqrt((p3(1)-p1(1))**2+(p3(2)-p1(2))**2)
c         classification du point critique:  valeur prope du jacobien
c          J=  | v11  v12 |
c              | v21  v22 |
c         valeurs propres  --> equation du 2ieme degre 
c              | v11-l   v12   | 
c              | v21    v22-l  |  =0
c
c         a2*l**2  +a1*l +a0 =0
c         a2=1
c         a1=-(v11+v22)
c         a0=v11*v22-v21*v12
c         delta=a1**2 -4*a0

          a1= -(vv(1,1)+vv(2,2))
          a0= vv(1,1)*vv(2,2) - vv(2,1)*vv(1,2)
          delta=a1**2 -4.D0*a0
          ddmin(1)=vv(1,1)
          ddmin(2)=vv(1,2)
          ddmin(3)=vv(2,1)
          ddmin(4)=vv(2,2)
          i1=0.D0
          i2=0.D0
          if(delta.ge.0.)then
            delta=sqrt(delta)
            rr1=(-a1+delta)/2.D0
            rr2=(-a1-delta)/2.D0
          else
            delta=sqrt(abs(delta))
            rr1=-a1/2.D0
            i1=delta/2.D0
            rr2=rr1
            i2=-i1
          endif
          r1=rr1
          r2=rr2
c         CLASSIFICATION
          if(rr1.eq.0.D0 .and.rr2.eq.0.D0
     +    .and. (i1.ne.0.D0 .or. i2.ne.0.D0))then
c           point centre
            typ='PC'
          elseif(rr1.gt.0.D0 .and. rr2.gt.0.D0
     +    .and.(  i1.ne.0.D0 .or. i2.ne.0.D0))then
c           foyer repulseur
            typ='Fr'
          elseif(rr1.lt.0.D0 .and. rr2.lt.0.D0
     +    .and. (i1.ne.0.D0 .or. i2.ne.0.D0))then
c           foyer attracteur
            typ='Fa'
          elseif(rr1.gt.0.D0 .and. rr2.gt.0.D0
     +      .and. i1.eq.0.D0 .and. i2.eq.0.D0)then
c           noeud repulseur
            typ='Nr'
          elseif(rr1.lt.0.D0 .and. rr2.lt.0.D0
     +       .and.i1.eq.0.D0 .and. i2.eq.0.D0)then
c           noeud attracteur
            typ='Na'
          elseif(rr1*rr2.lt.0.D0
     +      .and. i1.eq.0.D0 .and. i2.eq.0.D0)then
c           point selle
            typ='PS'
c           vecteurs propres
            call eigvct2(vv,r1,r2,vp1,vp2)
            mvp1=sqrt(vp1(1)**2+vp1(2)**2)
            mvp2=sqrt(vp2(1)**2+vp2(2)**2)
            do k=1,2
              if(mvp1.ne.0.)then
                vp1(k)=vp1(k)*perimetre/(3.*maxnbp*mvp1)
              endif
              if(mvp2.ne.0.)then
                vp2(k)=vp2(k)*perimetre/(3.*maxnbp*mvp2)
              endif
            enddo
          else
            typ='??'
cx            call instxt(outfil,' POINT PEAU NON CLASSIFIE ?... ')
cx            call afftxt(outfil)
cx            print*,' POINT PEAU NON CLASSIFIE ?... '
cx            print*,'    r1=',r1,' i1=',i1
cx            print*,'    r2=',r2,' i2=',i2
cx            print*,'   det=',det
cx            print*,'   delta=',delta
cx            print*,'   v11,v12=',vv(1,1),vv(1,2)
cx            print*,'   v21,v22=',vv(2,1),vv(2,2)
          endif
        endif
      endif
      end
