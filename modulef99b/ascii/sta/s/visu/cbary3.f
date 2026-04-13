      subroutine cbary3(p1,p2,p3,p0,cb)
      real p1(2),p2(2),p3(2),p0(2)
      double precision cb(3)
c     renvoie dans cb les coordonnees barycentriques de p0
c     dans le triangle p1,p2,p3

      double precision surf,s1,s2,s3
      double precision v1(3),v2(3),p01(3),p02(3),p03(3)
      integer k
       
        do k=1,2
          v1(k)=p2(k)-p1(k)
          v2(k)=p3(k)-p1(k)
          p01(k)=p1(k)-p0(k)
          p02(k)=p2(k)-p0(k)
          p03(k)=p3(k)-p0(k)
        enddo
        surf=v1(1)*v2(2)-v2(1)*v1(2)
        s1=p02(1)*p03(2)-p03(1)*p02(2)
        s2=p03(1)*p01(2)-p01(1)*p03(2)
        s3=p01(1)*p02(2)-p02(1)*p01(2)
        if(surf.lt.0.)then
          print*,'CBARY3: TRIANGLE MAL ORIENTE...',surf
        elseif(surf.eq.0.)then
          print*,'CBARY3: TRIANGLE NUL...',surf,s1,s2,s3
          cb(1)=s1
          cb(2)=s2
          cb(3)=s3
          return
        endif
        cb(1)=abs(s1/surf)
        cb(2)=abs(s2/surf)
        cb(3)=abs(s3/surf)
      end
