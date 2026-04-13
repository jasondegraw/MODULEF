      subroutine ini_iso4
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(sviso(fmark).eq.surfaces_iso)then
        call setitm(pticod(surf_vol_iso),'Isovaleurs\\Surfaciques')
      else
        call setitm(pticod(surf_vol_iso),'Isovaleurs\\Volumiques')
      endif
      end
