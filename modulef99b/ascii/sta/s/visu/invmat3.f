      subroutine  invmat3(mat,mat1)
      integer n
      parameter(n=3)
      real mat(n,n),mat1(n,n)
c     elle inverse la matrice mat et donne mat1
      
      real   bi,ci,yi,wi,eps
      dimension        bi(n),ci(n),zi(n)
      integer  zi,pi,o,j,k,l,m
      data eps/0.1e-30/
c
c     recopie mat dans mat1(n,n)
      do 1  k=1,n,1
        do 2  l=1,n,1
          mat1(k,l)=mat(k,l)
2       continue
1     continue
c
c     inversion de mat1 par la methode de gauss-jordan et ellimination
      do 3 k=1,n,1
        zi(k)=k
3     continue
      do 4 k=1,n,1
        m=k
        yi=mat1(k,k)
        l=k-1
        pi=k+1
        o=pi
30      if(o.gt.n)goto 5
        wi=mat1(k,o)
        if (abs(wi).le.abs(yi)) goto 40
        m=o
        yi=wi
40      continue
        o=o+1
        goto 30
5       continue
        if (abs(yi).lt.eps)goto 100
        do 6 o=1,n,1
          ci(o)=mat1(o,m)
          mat1(o,m)=mat1(o,k)
          mat1(o,k)=-ci(o)/yi
          mat1(k,o)=mat1(k,o)/yi
          bi(o)=mat1(k,o)
6       continue
        mat1(k,k)=1./yi
        o=zi(k)
        zi(k)=zi(m)
        zi(m)=o
        do 7 m=1,n,1
          if (m.gt.l.and.m.lt.pi) goto 7
          do 8 o=1,n,1
            if (o.gt.l.and.o.lt.pi)goto 8
            mat1(m,o)=mat1(m,o)-bi(o)*ci(m)
8         continue
7       continue
4     continue
      do 9 l=1,n,1
        m=zi(l)
        o=l
31      if (m.eq.o)goto 10
        do  11 k=1,n,1
          wi=mat1(o,k)
          mat1(o,k)=mat1(m,k)
          mat1(m,k)=wi
11      continue
        k=zi(m)
        zi(m)=zi(o)
        zi(o)=k
        m=k
        goto 31
10      continue
9     continue
c     dans mat1 on a l'inverse de mat
      return

100   continue
      print*,'error invmat3: no inversible matrix'
      print*,(' mat(1,',j,')=',mat(1,j),j=1,n)
      print*,(' mat(2,',j,')=',mat(2,j),j=1,n)
      print*,(' mat(3,',j,')=',mat(3,j),j=1,n)
      print*,(' mat(4,',j,')=',mat(n,j),j=1,n)
      end
