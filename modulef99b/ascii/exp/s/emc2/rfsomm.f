      integer function rfsomm(is)
c-----------------------------------------------------------------------
c     donner la reference du sommet is
c-----------------------------------------------------------------------
      include 'emc2_commons.ins'
      integer is
      if(refs(is).gt.0) then
         rfsomm = nuref(gauche, refs(is))
      elseif(refs(is).lt.0) then
         rfsomm = nuref(droit,-refs(is))
      else
        rfsomm = 0
      endif
      end
