      subroutine copyc(coor2,dim2,coor1,dim1,nb)
      integer dim2,dim1,nb
      real coor2(dim2,nb),coor1(dim1,nb)

      integer i,k

      do i=1,nb
        do k=1,dim2
          if(k.le.dim1)then
            coor2(k,i)=coor1(k,i)
          else
            coor2(k,i)=0.
          endif
        enddo
      enddo
      end
