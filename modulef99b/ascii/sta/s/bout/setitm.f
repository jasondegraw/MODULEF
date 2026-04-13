      subroutine setitm(ptbut,itm)
      integer ptbut
      character*(*) itm
c     affect un nouveau texte au bouton ptbut
c     et fait un affichage
c     en in:
c       ptbut = pointeur sur bouton
c        itm  = texte a afficher sur le bouton
       include 'boutons.ins'
       include 'external_boutons.ins'
C ======================================================================
      integer litm
      real fen(4)
      data fen/4*0./

      if(ptbut.le.0)return
      litm=len(itm)
      if(litm.gt.0)then
        item(ptbut)=itm(1:litm)
      endif
      litem(ptbut)=litm
      call prpbut(fen,ptbut)
      call butaff(ptbut)
      end
