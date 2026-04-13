      subroutine ini_iso2
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(spciso.eq.standard_iso)then
        call setitm(pticod(type_iso),'Standard')
      elseif(spciso.eq.arc_en_ciel_iso)then
        call setitm(pticod(type_iso),'Arc_en_ciel')
      elseif(spciso.eq.thermique_iso)then
        call setitm(pticod(type_iso),'Thermique')
      elseif(spciso.eq.maxi_iso)then
        call setitm(pticod(type_iso),'Max_iso')
      elseif(spciso.eq.noir_blanc_iso)then
        call setitm(pticod(type_iso),'Noir & Blanc')
      elseif(spciso.eq.geo_iso)then
        call setitm(pticod(type_iso),'Geographique')
      else
        call setitm(pticod(type_iso),'Personelle')
      endif
      end
