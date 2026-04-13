      subroutine invbas
c     inversion de la base des couleurs
      include 'td2d.ins'
c=======================================================================================
      integer i,k,imem
      real rmem

      if(fmark.le.0)return
      do i=1,(nbbase(fmark)-1)/2
        do k=1,3
          rmem=colbas(k,i,fmark)
          colbas(k,i,fmark)=colbas(k,nbbase(fmark)-i,fmark)
          colbas(k,nbbase(fmark)-i,fmark)=rmem
        enddo
        imem=odrbas(i,fmark)
        odrbas(i,fmark)=odrbas(nbbase(fmark)-i,fmark)
        odrbas(nbbase(fmark)-i,fmark)=imem
      enddo
      end
