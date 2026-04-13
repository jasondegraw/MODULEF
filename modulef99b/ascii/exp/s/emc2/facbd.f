      subroutine facbd(aadr)
      integer aadr
c
c     elle efface l'element de bd d'adresse aadr
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      logical ffac
 
      if(aadr.eq.nil)then
        return
      endif
 
      call ligh3(-1,-1,fond)
      call draw3(0)
      call inqfac(ffac)
      if(.not.ffac)then
c       tektro ou device sans effacement selectif
        call thick(epafac)
      else
        call thick(mince)
      endif
      call drawad(abs(aadr),-1)
      end
