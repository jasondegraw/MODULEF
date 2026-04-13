      integer function rfaret(it,ia)
c-----------------------------------------------------------------------
c     donner la reference de l'arete ia du triangle it si it non nul
c     donner la reference de l'arete ia de aretbd
c-----------------------------------------------------------------------
      include 'emc2_commons.ins'
      integer it,ia,i
      if(it.eq.0) then
        i = ia
      else
        i = nsea(ia,it)
      endif
      if(i .lt.0) then
        i = refa(-i)
        if(i.gt.0) then
          i = nuref(gauche,i)
        elseif(i.lt.0) then
          i = nuref(droit,-i)
        else
          print *,' rfaret: BIZARRE it,ia,i=',it,ia,i
     +          ,'on la met la ref a 0'
          i = 0
        endif
      else
        i = 0
      endif
      rfaret = i
      end
