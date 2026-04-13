      subroutine facf(ff)
      real ff(4)
c     efface la fenetre ff
      include 'td2d.ins'
c=============================================================
      integer coltxt,colfnd
      
      if(stere)then
        call ligh3(-1,-1,0)   !  noir
      else
        call colbut(ptecran,colfnd,coltxt)
        call ligh3(-1,-1,colfnd) !   couleur du fond
      endif
      call clip(.false.)
      call thick(0.5)
      call draw3(0)
      call rect(ff(1),ff(3),ff(2),ff(4))
      call debfac(0)
        call rect(ff(1),ff(3),ff(2),ff(4))
      call finfac
c      call update
      end
