      subroutine rot2d(trf,alpha,x,y)
      double precision trf(3,3),trf0(3,3)
      real alpha,x,y
c
      trf0(1,1)=cos(alpha)
      trf0(2,1)=sin(alpha)
      trf0(3,1)=0.
      trf0(1,2)=-sin(alpha)
      trf0(2,2)= cos(alpha)
      trf0(3,2)=0.
      trf0(1,3)=0.
      trf0(2,3)=0.
      trf0(3,3)=1.
c
      call trl2d(trf,-x,-y)
      call cmp2d(trf,trf0)
      call trl2d(trf,x,y)
      end
