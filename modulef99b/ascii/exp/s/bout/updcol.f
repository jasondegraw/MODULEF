      subroutine updcol
c     update la table tcbut selon le nombre de couleurs du terminal
      include 'boutons.ins'
      include 'external_boutons.ins'
C ======================================================================
      integer i,j,nbcol

      call inbcol(nbcol)

      if(nbcol.eq.2)then  ! cas du noir et blanc 
        do i=1,nbcoul
          tcbut(1,i)=0
          tcbut(2,i)=1 
          tcbut(3,i)=1
          tcbut(4,i)=0
        enddo
      else
        do i=1,nbcoul
          do j=1,4   ! mise a jour de tcbut
            call setcol(rvb(1,j,i),rvb(2,j,i),rvb(3,j,i))
            call inqnco(tcbut(j,i))
          enddo
        enddo
      endif
      end       
