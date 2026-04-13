      integer function anal0(action,scan)
      integer mxpile,ppile,type
      parameter (mxpile = 256)
      integer pile(mxpile),action
      external action,scan
      integer e,i,vrai,instru
      parameter (vrai = 0)
      logical retour
      include 'designation.ins'
c
c     teste si c"est la premiere fois que l'on rentre dans l"analyseur
c
      i=action(-1)
      ppile = 1
      pile(ppile) = 1
10    continue
      e = elemen(pile(ppile))
      if(e.ge.0) then
c       terminaux ou pas de test (e=0)
        retour = e.eq.0.or.e.eq.type
      elseif(e.lt.0) then
c       non terminal
        if(ppile.lt.mxpile) then
          ppile = ppile + 1
          pile(ppile) = -e
          goto 10
        else
          print *,' overflow de la pile de l''analyseur'
          anal0 = 1
          return
        endif
      endif
c     on interprete la suite des autres champs action tscan tgoto 
c      si retour est vrais
c----------------------------------------------------------------
c       branchement en retour de non terminal 
20    continue
      instru = pile(ppile)
c     action
      if(retour.and.act(instru).ne.0) then
         i = action (abs(act(instru)))
         if(act(instru).lt.0) then
           retour = i.eq.vrai
         endif
      endif
      if(retour) then
c       instruction vraie on fait le scan et le goto
c       1 ) le scan 
        if(tscan(instru).eq.vrai) then
          call scan(type)
        endif
        if(tgoto(instru).gt.0) then
          instru = tgoto(instru)
        else
          retour = tgoto(instru).eq.0
          ppile = ppile - 1
          if(ppile.gt.0)  then
            goto 20
          else
            anal0 = 0
            print *,' underflow de la pile de l''analyseur'
            return
          endif
        endif  
      else
c       instruction fausse: on passe en sequence
        instru = instru + 1
      endif
      pile(ppile) = instru
      goto 10
      end          
