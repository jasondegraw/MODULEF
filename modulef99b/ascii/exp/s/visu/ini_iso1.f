      subroutine ini_iso1
       include 'td2d.ins'
      external pticod
      integer  pticod
c ======================================================================
      if(fmark.le.0)return
c      if(nbcolo.le.8)then
c        filiso(fmark)=traits_iso
c      endif
      if(filiso(fmark).eq.traits_iso)then
        call setitm(pticod(traits_iso),'Trace\\Traits')
      else
        call setitm(pticod(traits_iso),'Trace\\Remplissage')
      endif
      end
