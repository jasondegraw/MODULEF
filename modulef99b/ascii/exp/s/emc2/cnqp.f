      double precision function cnqp(cnp,p)
      double precision cnp(6),p(0:3)
      include 'emc2_cr8.ins'
c
c     rend la valeur de la conique pour le point p
c
      double precision d,cnq(6)
      integer i
      cnqp = 0.
      if(p(0).eq.vide) return
      d=max(abs(cnp(1)),abs(cnp(2)),abs(cnp(3)),abs(cnp(4)),abs(cnp(5))
     +     ,abs(cnp(6)))
      if(d.eq.0.)then
        cnqp=0.
        return
      endif
      do 1 i=1,6
        cnq(i)=cnp(i)/d
1     continue
      cnqp=cnq(1)*p(1)**2 + cnq(2)*p(2)**2 + cnq(3) + cnq(4)*p(1)*p(2)
     +   + cnq(5)*p(1) + cnq(6)*p(2)
      end
