      subroutine v_ishrink(coord,nbs,dim,vshrnk)
      integer nbs,dim
      real vshrnk,coord(dim,nbs)
      include 'td2d_params.ins'  
          
      real vbary(3)
      integer i,k
      real vishrnk

      if(vshrnk.eq.0.)return
      vishrnk=vshrnk/(vshrnk-1.)   ! transformation inverse
      do k=1,dim
        vbary(k)=0.
      enddo
      do i=1,nbs
        do k=1,dim
          vbary(k)=vbary(k)+coord(k,i)
        enddo
      enddo
      do k=1,dim
        vbary(k)=vbary(k)/nbs
      enddo

      do i=1,nbs
        do k=1,dim
          coord(k,i)= (1.-vishrnk)*coord(k,i)
     +           + vishrnk*vbary(k) 
        enddo
      enddo
      end

