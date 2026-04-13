      subroutine v_shrink(coord,nbs,dim,vshrnk)
      integer nbs,dim
      real vshrnk,coord(dim,nbs)
      include 'td2d_params.ins'  
          
      real vbary(3)
      integer i,k
      
      if(vshrnk.eq.0.)return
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
          coord(k,i)= (1.-vshrnk)*coord(k,i)
     +           + vshrnk*vbary(k) 
        enddo
      enddo
      end
