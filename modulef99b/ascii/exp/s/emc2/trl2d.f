      subroutine trl2d(trf,x,y)
      double precision trf(3,3),trf0(3,3)
      real x,y

      trf0(1,1)=1.
      trf0(2,1)=0.
      trf0(3,1)=0.
      trf0(1,2)=0.
      trf0(2,2)=1.
      trf0(3,2)=0.
      trf0(1,3)=x
      trf0(2,3)=y
      trf0(3,3)=1.
      call cmp2d(trf,trf0)
      end
