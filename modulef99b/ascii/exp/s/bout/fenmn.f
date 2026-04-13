      subroutine fenmn(nmfen,fen)
      real fen(4)
      character*(*) nmfen
c     defini diferentes fenetres pour les menus
c   en in:
c      nmfen = nom de la fenetre
c        fen = fenetre (en cm.)
       include 'menus.ins'
c===============================================================
      integer i,lbuf
      character*255 buf

      do i=1,nbfen
        if(nmfen.eq.nomfen(i)(1:lnfen(i)))then
          buf=nmfen 
          lbuf=len(nmfen)
          if(verbose)then
            call wchars(
     +       'FENMN: nom de fenetre deja defini "'                      #FR
c    +       'FENMN: viewport name still define "'                      #GB
     +      //buf(1:lbuf)//'"')   
          endif
          fenmen(1,i)=min(fen(1),fen(2))
          fenmen(2,i)=max(fen(1),fen(2))
          fenmen(3,i)=min(fen(3),fen(4))
          fenmen(4,i)=max(fen(3),fen(4))
          return
        endif
      enddo
      if(nbfen.gt.maxmen)then
        call wchars('FENMN: overflow pile des fenetres')                #FR
c       call wchars('FENMN: viewport stack overflow ')                  #GB
        return
      endif
      nbfen=nbfen+1
      lnfen(nbfen)=len(nmfen) 
      nomfen(nbfen)=nmfen
      adrmen(nbfen)=0 ! pas de menu affiche dans cette fenetre 
      stkmen(nbfen)=0
      fenmen(1,nbfen)=min(fen(1),fen(2))
      fenmen(2,nbfen)=max(fen(1),fen(2))
      fenmen(3,nbfen)=min(fen(3),fen(4))
      fenmen(4,nbfen)=max(fen(3),fen(4))
      end
