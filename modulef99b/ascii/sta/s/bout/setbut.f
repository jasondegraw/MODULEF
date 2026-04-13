      subroutine setbut(ptbut,itm,litm,val,etaon,etaact,etaaff)
      integer ptbut,litm
      character*(*) itm
      logical etaon,etaact,etaaff
      real val
c     affecte au bouton pointe par ptbut :
c          typ,cod,lcod,icod,itm,litm,val,etaon,etaact,etaaff
c     et FAIT UN AFFICHAGE SI IL Y A LIEU  ( MET L'ECRAN A JOUR )
c     en in:
c       ptbut = pointeur sur bouton
c      itm    = item ( chaine associee au bouton)
c     litm    = nombre de caracteres de 'itm'
c      val    = valeur associee au bouton
c     etaon   = etat  on/off du bouton
c     etaact  = etat actif/inactif du bouton
c     ataaff  = etat affiche/non_affiche du bouton
       include 'boutons.ins'
c ======================================================================
      logical draw,prepar
      real fen(4)

      if(ptbut.le.0)return
      prepar=.false.
      draw=.false.
      if(item(ptbut)(1:litem(ptbut)).ne.itm(1:litm))then
        item(ptbut)(1:litm)=itm
        litem(ptbut)=litm
        prepar=.true.
      endif
      if(onoff(ptbut).neqv.etaon)then
        draw=.true.
      endif
      if(desbut(ptbut).neqv.etaact)then
        draw=.true.
      endif
      if(affic(ptbut).neqv.etaaff)then
        draw=.true.
      endif
      onoff(ptbut) =etaon
      desbut(ptbut)=etaact
      affic(ptbut) =etaaff
      if(typbut(ptbut).eq.curs)then
        if(affic(ptbut))then
          call valcur(ptbut,val)
        endif
      else
        valgra(ptbut)=val
      endif

      if(prepar)then
c        pour dire de ne pas faire le recalcul des coordonnees en cm.
         fen(1)=0.
         fen(2)=0.
         fen(3)=0.
         fen(4)=0.
         call prpbut(fen,ptbut)
         call butaff(ptbut)
      else
        if(draw)then
c          call clrbut(ptbut,0)
          call butaff(ptbut)
        endif
      endif
      if(.not.affic(ptbut))then
         call clrbut(ptbut,0)
      endif
      end

