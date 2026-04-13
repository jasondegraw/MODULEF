      subroutine intertri(p3,p2,p,bbool)
      real p3(3,3),p2(3,2),p(3)
      logical bbool
c     calcul l'intersection de la 1/2 droite p2 avec le triangle p3
c     on met a jour p si il est plus pres de l'observateur
       include'td2d.ins'
c ======================================================================
      real v1(3),v2(3),vv(3),d,plan(4),lambda,n(3,3),q(3),d1,d2
      integer next3(3),i,j,k
      data next3/2,3,1/
       
      bbool=.false. ! on n'a pas modifie p 
c     plan du plan du triangle
      do k=1,3
        v1(k)=p3(k,2)-p3(k,1)
        v2(k)=p3(k,3)-p3(k,1)
      enddo
      vv(1)=v1(2)*v2(3)-v2(2)*v1(3)
      vv(2)=v1(3)*v2(1)-v2(3)*v1(1)
      vv(3)=v1(1)*v2(2)-v2(1)*v1(2)
      d=sqrt(vv(1)**2+vv(2)**2+vv(3)**2)
      if(d.le.1.e-20)then
c        print*,'intertri'
c        do i=1,3
c          print*,'p3=',(p3(k,i),k=1,3)
c        enddo
c        do i=1,2
c          print*,'p2=',(p2(k,i),k=1,3)
c        enddo
c        print*,'p=',p
c        print*,'v1=',v1
c        print*,'v1=',v1
c        print*,'vv=',vv
c        print*,'d=',d
        return
      endif
      plan(4)=0.
      do k=1,3
        plan(k)=vv(k)/d
        plan(4)=plan(4)-plan(k)*p3(k,1)
      enddo

c     q =  intersection de la 1/2 droite avec le plan
      lambda=( plan(1)*p2(1,1)+plan(2)*p2(2,1)+plan(3)*p2(3,1)+plan(4) )
     +      /( plan(1)*(p2(1,1)-p2(1,2))
     +        +plan(2)*(p2(2,1)-p2(2,2))
     +        +plan(3)*(p2(3,1)-p2(3,2)) )
      do k=1,3
        q(k)=p2(k,1)+lambda*(p2(k,2)-p2(k,1))
      enddo

c     q est il  dans le triangle?
      do i=1,3 ! pour les 3 petits triangles 
        do k=1,3
          v1(k)=p3(k,i)-q(k)
          v2(k)=p3(k,next3(i))-q(k)
        enddo
        n(1,i)=v1(2)*v2(3)-v2(2)*v1(3)
        n(2,i)=v1(3)*v2(1)-v2(3)*v1(1)
        n(3,i)=v1(1)*v2(2)-v2(1)*v1(2)
      enddo
      do i=1,2  ! les 2 produits scalaires des produits vectoriels 
        vv(i)=n(1,3)*n(1,i)+n(2,3)*n(2,i)+n(3,3)*n(3,i)
      enddo
      if(vv(1).gt.0..and.vv(2).gt.0.)then ! q est dans le triangle 
        if(affichage.eq.proximite)then
          d1=infini
          do i=1,3    ! on cherche le sommet j le + proche de q 
            d2=(q(1)-p3(1,i))**2+(q(2)-p3(2,i))**2+(q(3)-p3(3,i))**2
            if(d2.lt.d1)then
              j=i
              d1=d2
            endif
          enddo
          do k=1,3
            q(k)=p3(k,j)
          enddo
        endif
c       q est il plus proche de l'observateur que le point p ?
        d1=(q(1)-pobs(1,fmark))**2+(q(2)-pobs(2,fmark))**2
     +                            +(q(3)-pobs(3,fmark))**2
        d2=(p(1)-pobs(1,fmark))**2+(p(2)-pobs(2,fmark))**2
     +                            +(p(3)-pobs(3,fmark))**2
        if (d1.lt.d2)then
          do k=1,3
            p(k)=q(k)
          enddo
          bbool=.true. ! on a modifie p 
          call txt3d('X',1,p(1),p(2),p(3))
        endif
      endif
      end                 
