      subroutine rpr(p1,p2,p3,matp,matp1,matv,matv1)
      real p1(3),p2(3),p3(3),matp(4,4),matp1(4,4)
      real matv(3,3),matv1(3,3)
c     cree matp matrice de changement de repere  pour des points
c     cree matv matrice de changement de repere  pour des vecteurs
c     matX  passe du repere general au repere local du triangle p1,p2,p3
c     matX1 passe du repere local du triangle p1,p2,p3 au repere general
        
      real v2(3),v3(3),mv2,mv3,u(3),v(3),w(3)
      integer k
       
      do k=1,3
        matp1(4,k)=0.
      enddo
      matp1(4,4)=1.
      do k=1,3
        v2(k)=p2(k)-p1(k)
        v3(k)=p3(k)-p1(k)
      enddo
      mv2=sqrt(v2(1)**2+v2(2)**2+v2(3)**2)
      mv3=sqrt(v3(1)**2+v3(2)**2+v3(3)**2)
      do k=1,3
        v2(k)=v2(k)/mv2
        v3(k)=v3(k)/mv3
        u(k)=v2(k)
      enddo
      call prdvct(u,v3,w)
      call prdvct(w,u,v)
      do k=1,3
        matp1(k,1)=u(k)
        matv1(k,1)=u(k)
        matp1(k,2)=v(k)
        matv1(k,2)=v(k)
        matp1(k,3)=w(k)
        matv1(k,3)=w(k)
        matp1(k,4)=p1(k)
      enddo
c     mat1 passe du repere local au repere general
      call invmat(matp1,matp)
      call invmat3(matv1,matv)
      end
