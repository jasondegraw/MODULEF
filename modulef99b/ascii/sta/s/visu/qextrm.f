      subroutine qextrm(coord,nbs,dim,pto)
      integer nbs,dim,pto
      real coord(dim,nbs)
c     calcul les extrema de coors pour l'objet pto
            include 'td2d.ins'
c=============================================================================
      integer i,k
      real maxd

      if(nbs.gt.0)then
        do k=1,dim
          extrem(1,k,pto)= infini
          extrem(2,k,pto)=-infini
        enddo
      else
        do k=1,dim
          extrem(1,k,pto)=0.
          extrem(2,k,pto)=1.
        enddo
        return
      endif
 
      do i=1,nbs
        do k=1,dim
          extrem(1,k,pto)=min(extrem(1,k,pto),coord(k,i))
          extrem(2,k,pto)=max(extrem(2,k,pto),coord(k,i))
        enddo
      enddo
      maxd=0.
      do k=1,dim ! recherche la plus grande dimension
        maxd=max(maxd, extrem(2,k,pto)-extrem(1,k,pto))
      enddo
      do k=dim+1,3 ! on complete en z si dim=2
        extrem(1,k,pto)=0.
        extrem(2,k,pto)=maxd/4.
      enddo
      do k=1,dim
        if(extrem(2,k,pto)-extrem(1,k,pto) .eq. 0.d0)then ! si  plat
          extrem(2,k,pto)=extrem(1,k,pto)+maxd/4. ! on affecte une epaisseur
        endif
      enddo
      end
