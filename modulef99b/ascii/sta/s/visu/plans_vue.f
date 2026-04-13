      subroutine plans_vue(ptf,plans)  
      integer ptf
      real plans(4,6)
c     renvoie les 6 equations des plans limitants la visualisation
      include 'td2d.ins'
c ======================================================================
      real bbeta,mat(4,4),mat1(4,4),dx,dy,pp(4,6),qq(4,6)
      double precision v1(3),v2(3),vv(3),d
      real msq(4),dd
      integer i,j,k
      integer next4(4)
      data next4/2,3,4,1/
       
      dd=0.
      do k=1,3
        dd=dd+(pobs(k,ptf)-pvu(k,ptf))**2
      enddo
      dd=sqrt(dd)  ! distance observateur pvu

      dx=f(2,ptf)-f(1,ptf)
      dy=f(4,ptf)-f(3,ptf)
      bbeta=atan(dy/dx*tan(alpha(ptf)))
c            Calcul des matrices de changement de repere
      call matuni(mat)            ! Matrice unitee  
      call reperr(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +           ,pvu(1,ptf),pvu(2,ptf),pvu(3,ptf)                                         
     +           ,verti(ptf),mat)
c     Ici mat transforme un point x,y,z du repere general 
c     en un point du repere observateur.
c     Pour passer de repere observateur au repere general, il faut l'inverse de mat.
      call invmat(mat,mat1)          ! Inverse de mat dans mat1.              

c     dans le repere observateur les 6 plans sont
c     x +- z*tan(alpha) =0      ou  x +- masque(1/2,ptf)=0
c     y +- z*tan(beta)  =0      ou  y +- masque(3/4,ptf)=0
c     z + zmin =0
c     z + zmax =0
      do i=1,6
       pp(3,i)=-1.
       pp(4,i)=1.
       qq(3,i)=0.
       qq(4,i)=1.
      enddo
c     points par lesquels passent les 5 plans
      if(alpha(ptf).gt.0.)then
        pp(1,1)=tan(alpha(ptf))
        pp(2,1)=tan(bbeta)
  
        pp(1,2)=-tan(alpha(ptf))
        pp(2,2)=tan(bbeta)
  
        pp(1,3)=-tan(alpha(ptf))
        pp(2,3)=-tan(bbeta)
  
        pp(1,4)=tan(alpha(ptf))
        pp(2,4)=-tan(bbeta)
      else
c       masque non deformant   msq
        call qmsq(masque(1,ptf),f(1,ptf),msq)
        dx=0.5*(msq(2)-msq(1))
        dy=0.5*(msq(4)-msq(3))
        msq(1)=-dx
        msq(2)= dx
        msq(3)=-dy
        msq(4)= dy
        pp(1,1)=msq(2)
        pp(2,1)=msq(4)
  
        pp(1,2)=msq(1)
        pp(2,2)=msq(4)
  
        pp(1,3)=msq(1)
        pp(2,3)=msq(3)
  
        pp(1,4)=msq(2)
        pp(2,4)=msq(3)
      endif
      do i=1,4
        do k=1,3     ! mise a l'echelle des points
          pp(k,i)=pp(k,i)*dd*0.5
        enddo
        qq(1,i)=pp(1,i)
        qq(2,i)=pp(2,i)
      enddo
 
c     observateur
      pp(1,5)=0.
      pp(2,5)=0.
      pp(3,5)=0.

cx      print*,' Points par lesquels passent les plans  /repere obs'
cx      do i=1,4
cx        print*,' i=',i,' point=',(pp(k,i),k=1,4)
cx      enddo

      do k=1,4      ! evalue les points dans le repere general 
        call trsfo1(pp(1,k),mat1)
      enddo
      if(alpha(ptf).eq.0.)then
        do k=1,4      ! evalue les points dans le repere general 
          call trsfo1(qq(1,k),mat1)
        enddo
      endif
cx      print*,' Points par lesquels passent les plans  /repere general'
cx      do i=1,4
cx        print*,' i=',i,' point=',(pp(k,i),k=1,4)
cx      enddo

      do i=1,4   ! les 4 plans 
        if(alpha(ptf).gt.0.)then
          do k=1,3
            v1(k)=dble(pp(k,i))-dble(pobs(k,ptf))
            v2(k)=dble(pp(k,next4(i)))-dble(pobs(k,ptf))
          enddo
          vv(1)=v1(2)*v2(3)-v2(2)*v1(3)
          vv(2)=v1(3)*v2(1)-v2(3)*v1(1)
          vv(3)=v1(1)*v2(2)-v2(1)*v1(2)
          d=sqrt(vv(1)**2+vv(2)**2+vv(3)**2)
          if(d.gt.0.)then
            vv(1)=vv(1)/d
            vv(2)=vv(2)/d
            vv(3)=vv(3)/d
          else
            print*,' plans_vue:'
            print*,'v1=',v1
            print*,'v2=',v2
            print*,'vv=',vv
            print*,'pobs=',(pobs(k,ptf),k=1,3)
            print*,'pp=',(pp(k,i),k=1,3)
            print*,'pp4=',(pp(k,next4(i)),k=1,3)
            print*,'d=',d
            print*,'ptf=',ptf,' i=',i,' next4=',next4(i)
          endif
          plans(1,i)=vv(1)
          plans(2,i)=vv(2)
          plans(3,i)=vv(3)
          plans(4,i)=-(vv(1)*pobs(1,ptf)
     +                +vv(2)*pobs(2,ptf)
     +                +vv(3)*pobs(3,ptf))
        else
          do k=1,3
            v1(k)=dble(pp(k,i))-dble(qq(k,i))
            v2(k)=dble(pp(k,next4(i)))-dble(qq(k,i))
          enddo
          vv(1)=v1(2)*v2(3)-v2(2)*v1(3)
          vv(2)=v1(3)*v2(1)-v2(3)*v1(1)
          vv(3)=v1(1)*v2(2)-v2(1)*v1(2)
          d=sqrt(vv(1)**2+vv(2)**2+vv(3)**2)
          if(d.gt.0.)then
            vv(1)=vv(1)/d
            vv(2)=vv(2)/d
            vv(3)=vv(3)/d
          endif
          plans(1,i)=vv(1)
          plans(2,i)=vv(2)
          plans(3,i)=vv(3)
          plans(4,i)=-(vv(1)*pp(1,i)
     +                +vv(2)*pp(2,i)
     +                +vv(3)*pp(3,i))
        endif
      enddo
      d=0.
      do k=1,3  ! plan passant par observateur
        plans(k,5)=pobs(k,ptf)-pvu(k,ptf)
        d=d+plans(k,5)**2
      enddo
      d=sqrt(d)
      do k=1,3   ! normalisation 
        plans(k,5)=plans(k,5)/d
      enddo
      plans(4,5)=-(plans(1,5)*pobs(1,ptf)
     +            +plans(2,5)*pobs(2,ptf)
     +            +plans(3,5)*pobs(3,ptf))
cx      print*,'Verification si pvu est bien vue ( <0 )'
cx      print*,'PLANS_VUE  pvu=',(pvu(k,ptf),k=1,3)
cx      print*,'  pobs=',(pobs(k,ptf),k=1,3)
cx      do i=1,5
cx        print*,'  i=',i,'  plans=',(plans(k,i),k=1,4)
cx        d=pvu(1,ptf)*plans(1,i)
cx     +   +pvu(2,ptf)*plans(2,i)
cx     +   +pvu(3,ptf)*plans(3,i)
cx     +   +plans(4,i)
cx        print*,'    puissance de pvu=',d
cx        d=pobs(1,ptf)*plans(1,i)
cx     +   +pobs(2,ptf)*plans(2,i)
cx     +   +pobs(3,ptf)*plans(3,i)
cx     +   +plans(4,i)
cx        print*,'    puissance de pobs=',d
cx        print*,'    Puissances des 4 points'
cx        do j=1,4
cx          d=pp(1,j)*plans(1,i)
cx     +     +pp(2,j)*plans(2,i)
cx     +     +pp(3,j)*plans(3,i)
cx     +             +plans(4,i)
cx          print*,'       Puissance du point',i,' =',d
cx        enddo         
cx      enddo
      end
