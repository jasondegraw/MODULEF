      integer function anal3(action,type)
      save
      integer mxpile,ppile,type
      parameter (mxpile = 256)
      integer pile(mxpile),action
      external action
      integer e,i,vrai,instru
      parameter (vrai = 0)
      logical retour
      include 'constr.ins'
      if(type.eq.0) then
c       teste si c'est la premiere fois que l'on rentre dans l'analyseur
c       ----------------------------------------------------------------
        ppile = 1
        instru = 0
        retour = .false.
        i=action(-1)
      endif
10    continue
c---------  le goto 
      if(retour) then
c       instruction vraie on fait le scan et le goto
        if(tgoto(instru).gt.0) then
          instru = tgoto(instru)
        else
          retour = tgoto(instru).eq.0
          ppile = ppile - 1
          if(ppile.gt.0)  then
            goto 30
          else
            anal3 = 0
            print *,' underflow de la pile de l''analyseur 2'
            ppile = 1
            pile(ppile) = 1
            return
          endif
        endif  
      else
c       instruction fausse: on passe en sequence
        instru = instru + 1
      endif
      pile(ppile) = instru
20    continue
      e = elemen(pile(ppile))
      if(e.ge.0) then
c       terminaux ou pas de test (e=0)
        retour = e.eq.0.or.e.eq.type
      elseif(e.lt.0) then
c       non terminal
        if(ppile.lt.mxpile) then
          ppile = ppile + 1
          pile(ppile) = -e
          goto 20
        else
          print *,' overflow de la pile de l''analyseur 2'
          ppile = 1
          pile(ppile) = 1
          anal3 = 1
          return
        endif
      endif
c     on interprete la suite des autres champs action tscan tgoto 
c      si retour est vrais
c----------------------------------------------------------------
c       branchement en retour de non terminal 
30    continue
      instru = pile(ppile)
c--------    l'action
      if(retour.and.act(instru).ne.0) then
         i = action (abs(act(instru)))
         if(act(instru).lt.0) then
           retour = i.eq.vrai
         endif
      endif
c---------   le scan 
      if(retour.and.tscan(instru).eq.vrai) then
        anal3 = -1
        return 
      endif
      goto 10
      end          
