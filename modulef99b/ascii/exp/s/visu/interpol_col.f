      subroutine interpol_col(c1,c2,r,v,b,n,nbcolo,indx,b1,b2)
      integer n,indx,nbcolo
      real c1(3),c2(3),r(0:nbcolo-1),v(0:nbcolo-1),b(0:nbcolo-1)
      logical b1,b2  ! c1,c2 inclus

      integer i,k,deb,ifin
      real a,cc1(3),cc2(3),cc(3),eps
      logical rgb                   
      parameter(eps=0.01)


      if(  abs(c1(1)-c1(2)).le.eps
     +.and.abs(c1(2)-c1(3)).le.eps
     +.and.abs(c1(3)-c1(1)).le.eps
     +.or. abs(c2(1)-c2(2)).le.eps
     +.and.abs(c2(2)-c2(3)).le.eps
     +.and.abs(c2(3)-c2(1)).le.eps
     +)then ! c1 ou c2 sur droite des gris --> interpole en rgb
        rgb=.true.      
      else  ! couleurs vrais  --> interpole en hsv
        rgb=.false.      
      endif
c      print*,'interpol_col  c1=',c1,' c2=',c2,' rgb=',rgb
      if(rgb)then
        do k=1,3
          cc1(k)=c1(k)
          cc2(k)=c2(k)
        enddo
      else
        call rgbhsv(c1(1),c1(2),c1(3),cc1(1),cc1(2),cc1(3))
        call rgbhsv(c2(1),c2(2),c2(3),cc2(1),cc2(2),cc2(3))
        if(cc1(1)-cc2(1).ge.0.5)then  ! difference des h > 0.5 (on tourne dans sens >0)
          cc2(1)=cc2(1)+1.
        elseif(cc2(1)-cc1(1).ge.0.5)then
          cc1(1)=cc1(1)+1.
        endif
      endif
      if(b1)then
        deb=0
      else
        deb=1
      endif
      if(b2)then
        ifin=n+1
      else
        ifin=n
      endif
c      print*,' indx=',indx,' c1=',c1,' c2=',c2
      do i=deb,ifin
        a=float(i)/float(n+1)
        do k=1,3
          cc(k)=(1.-a)*cc1(k) + a*cc2(k)
        enddo
        indx=mod(indx+1,nbcolo)
        if(rgb)then
          r(indx)=cc(1)
          v(indx)=cc(2)
          b(indx)=cc(3)
        else
          call hsvrgb(cc(1),cc(2),cc(3),r(indx),v(indx),b(indx))
        endif
c        print*,'       indx=',indx,' rvb=',r(indx),v(indx),b(indx)
      enddo
      end

