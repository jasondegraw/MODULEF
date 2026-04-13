      subroutine eigvct3(v,r1,r2,r3,vp1,vp2,vp3)
      integer dim
      parameter(dim=3)
      real v(dim,dim+1),r1,r2,r3,vp1(dim),vp2(dim),vp3(dim)
       
      double precision mat(dim,dim)
      double precision wi(dim),wr(dim),z(dim,dim),fv1(dim)
      integer i,j,ierr,iv1(dim),matz

      do i=1,dim
        do j=1,dim
          mat(i,j)=v(i,j)
        enddo
      enddo
      matz=1 ! pour avoir aussi les vecteurs propres
      call  rg(dim,dim,mat,wr,wi,matz,z,iv1,fv1,ierr)
      r1=wr(1)
      r2=wr(2)
      r3=wr(3)
      do i=1,dim
        vp1(i)=z(i,1)
        vp2(i)=z(i,2)
        vp3(i)=z(i,3)
      enddo
      end
