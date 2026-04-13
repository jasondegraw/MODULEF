      subroutine cnqsub (c1,lx,ly,c2)
      double precision c1(6),c2(6),lx(0:2),ly(0:2)
c-----------------------------------------------------------------------
c in :
c      c1 (x,y)=c1(1)*x**2+c1(2)*y**2+c1(3)+c1(4)*x*y+c1(5)*x+c1(6)*y
c      lx(x,y) = lx(0) + lx(1)*x + lx(2)*y
c      ly(x,y) = ly(0) + ly(1)*x + ly(2)*y
c out:
c      c2(x,y)=c1(lx(x,y),ly(x,y))
c      c2 (x,y)=c2(1)*x*y+c2(2)*y*y+c2(3)+c2(4)*x*y+c2(5)*x+c2(6)*y
c-----------------------------------------------------------------------
      integer i
      double precision un(0:2)
      data un/1.,0.,0./
 
      do 10 i=1,6
        c2(i)=0.
10    continue
      call cnqsu1 (c2,c1(1),lx,lx)
      call cnqsu1 (c2,c1(2),ly,ly)
      call cnqsu1 (c2,c1(3),un,un)
      call cnqsu1 (c2,c1(4),lx,ly)
      call cnqsu1 (c2,c1(5),lx,un)
      call cnqsu1 (c2,c1(6),ly,un)
      end
