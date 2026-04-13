      subroutine extr_msh3(pto,coord,som,nbs,nbe,dim,nb)
      integer nb,dim,pto,nbs,nbe,som(4,nbe)
      real coord(dim,nbs)
      include 'td2d.ins'
c=====================================================================
      integer i,j,k,l
      real maxd

      do j=1,dim
        extrem(1,j,pto)= infini
        extrem(2,j,pto)=-infini
      enddo
      do i=1,nbe
        do j=1,nb    ! pour les sommets de l'element i 
          l=som(j,i)
          do k=1,dim
            extrem(1,k,pto)=min(extrem(1,k,pto),coord(k,l))
            extrem(2,k,pto)=max(extrem(2,k,pto),coord(k,l))
          enddo
        enddo
      enddo
      maxd=0.
      do k=1,dim ! recherche la plus grande dimension
        maxd=max(maxd, extrem(2,k,pto)-extrem(1,k,pto))
      enddo
      if(dim.eq.2)then
        extrem(1,3,pto)=0.
        extrem(2,3,pto)=maxd/4.
      endif
      do k=1,dim
        if(extrem(2,k,pto)-extrem(1,k,pto) .eq. 0.d0)then ! si  plat
          extrem(2,k,pto)=extrem(1,k,pto)+maxd/4. ! on affecte une epaisseur
        endif
      enddo
      end
