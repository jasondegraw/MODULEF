      subroutine inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
      integer ptbut,typ,icod,lcod,litm,rflx
      character*(*) cod,itm
      logical etaon,etaact,etaaff
      real val
c     lit les valeurs associees au bouton pointe par ptbut :
c          typ,cod,lcod,icod,itm,litm,val,etaon,etaact,etaaff
c     en in:
c       ptbut = pointeur sur bouton
c     en out:
c       typ   = type du bouton
c       cod   = code caractere du bouton
c      lcod   = nombre de caracteres de 'cod'
c      icod   = code entier du bouton
c      itm    = item ( chaine associee au bouton)
c     litm    = nombre de caracteres de 'itm'
c      val    = valeur associee au bouton
c     etaon   = etat  on/off du bouton
c     etaact  = etat actif/inactif du bouton
c     ataaff  = etat affiche/non_affiche du bouton
c     rflx    = numero du reflexe associe au bouton

       include 'boutons.ins'
c ======================================================================
             
      if(ptbut.le.0)return
      typ=typbut(ptbut)
      icod=icode(ptbut)
      lcod=lcode(ptbut)
      if(lcod.gt.0)then
        cod(1:lcod)=code(ptbut)(1:lcod)
        cod(lcod+1:)=' '
      else
        cod(1:)=' '
      endif
      litm=min(litem(ptbut),len(itm)-1)
      if(litm.gt.0)then
        itm(1:litm)=item(ptbut)(1:litm)
        itm(litm+1:)=' '
      else
        itm(1:)=' '
      endif
      etaon=onoff(ptbut)
      etaact=desbut(ptbut)
      etaaff=affic(ptbut)
      val=valgra(ptbut)
      rflx=reflx(ptbut)
      end  
