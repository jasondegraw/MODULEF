      subroutine afiche(n)
      integer n
c     affiche la fenetre de niveau n en pile 
c     si n=0 affiche toutes les fenetres en pile
c     si n < 0 on n'affiche que le tour de la fenetre
      include 'td2d.ins'
c ======================================================================
      integer i,ptf

      if(n.eq.0)then
        call cleare(ptecran)  ! met l'ecran dans sa couleur de fond 
      endif
      do i=1,level
        if(n.eq.0.or.abs(n).eq.i)then
          ptf=stkfen(i)
          call drwfen(ptf)
          if(n.ge.0)then
            call afffen(ptf)
          endif
        endif
      enddo
      if(n.eq.0)call dsplay(0)
      end
