      subroutine cfbary3(p1,p2,p3,b0)
      real p1(2),p2(2),p3(2)
      double precision b0(3,3)
c     renvoie dans b0 les 3x3  coefs en x y z et cst de alpha ,beta,gamma
c      alpha, beta, gamma = coordonnees barycentriques dans le triangle p1,p2,p3
c     b0(1,*)= x(alpha) y(alpha)  cst(alpha)
c     b0(2,*)= x(beta)  y(beta)   cst(beta)
c     b0(3,*)= x(gamma) y(gamma)  cst(gamma)
c     dans le triangle p1,p2,p3 avec un point p, on a: alpha=(p2-p)x(p3-p)/surf
c     soit:
c              | x x2 x3 |
c       alpha= | y y2 y3 |  / surf
c              | 1  1  1 |
c                                 
c       alpha= x*(y2-y3) -y*(x2-x3) +x2*y3-x3*y2


      double precision surf,v1(2),v2(2)
      integer k
        
      do k=1,2
        v1(k)=p2(k)-p1(k)
        v2(k)=p3(k)-p1(k)
      enddo
      surf=v1(1)*v2(2)-v2(1)*v1(2)
      if(surf.le.0.)then
        print*,'CFBARY3: TRIANGLE MAL ORIENTE...',surf
        surf=-surf
      endif

      b0(1,1)= (p2(2)-p3(2))/surf              !  x(alpha)
      b0(1,2)=-(p2(1)-p3(1))/surf              !  y(alpha)
      b0(1,3)= (p2(1)*p3(2)-p3(1)*p2(2))/surf  !  cst(alpha)

      b0(2,1)= (p3(2)-p1(2))/surf              !  x(beta)
      b0(2,2)=-(p3(1)-p1(1))/surf              !  y(beta)
      b0(2,3)= (p3(1)*p1(2)-p1(1)*p3(2))/surf  !  cst(beta)     
                                      
      b0(3,1)= (p1(2)-p2(2))/surf              !  x(gamma)
      b0(3,2)=-(p1(1)-p2(1))/surf              !  y(gamma)
      b0(3,3)= (p1(1)*p2(2)-p2(1)*p1(2))/surf  !  cst(gamma)     
      end
