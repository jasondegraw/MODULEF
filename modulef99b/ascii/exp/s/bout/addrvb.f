      subroutine addrvb(rgb,indx)
c     mise a jour de rvb et tcbut
      real rgb(3,4)
      integer indx
      include 'boutons.ins'
c ======================================================================
      integer i,j
           
      nbcoul=nbcoul+1
      indx=nbcoul
      do j=1,4
        do i=1,3
          rvb(i,j,nbcoul)=rgb(i,j)
        enddo
        call setcol(rgb(1,j),rgb(2,j),rgb(3,j))
        call inqnco(tcbut(j,nbcoul))
      enddo
      end
