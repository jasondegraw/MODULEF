      subroutine ini_iso6
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(rvbiso(fmark).eq.rvb)then
        call setitm(pticod(rvbhsl),'RVB')
      else
        call setitm(pticod(rvbhsl),'HSL')
      endif
      end
