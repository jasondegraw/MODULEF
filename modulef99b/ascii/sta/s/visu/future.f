      subroutine future(stack,pstack,n,ind,maxrgl,
     +                   elemen,act,tgoto,tscan)
c      cherche les premiers terminaux possibles a un instant donne
      integer n,stack(n),pstack,ind,maxrgl
      integer  elemen(maxrgl),act(maxrgl),tgoto(maxrgl),tscan(maxrgl)
c=============================================================================
      integer i,ppile,mxpile
      parameter (mxpile = 256)
      integer pile(mxpile)
      integer indx
      integer oui,non
      parameter (oui=1,non=0)
      integer vrai
      parameter(vrai=0)
      integer mxterm,mxregl
      parameter(mxterm=5000,mxregl=5555)
      integer flag(mxregl)
c     tas des terminaux possibles
      integer termin(mxterm),pterm
c
c     
      do i=1,maxrgl
         flag(i)=non
      enddo
      do i=1,n
        pile(i)=stack(i)
      enddo
      ppile=pstack
      pterm=0
      indx=ind
c     ici au sommet de pile on a l'adresse de la regle suivante du scan
c       on ne poursuit l'analyse que jusqu'aux premiers terminaux (scan)
c          ou jusqu'a une action d'erreure
c
100   continue
      indx=pile(ppile)
      if(flag(indx).eq.oui)then
        call dump1(termin,-pterm)
        return
      endif
      flag(indx)=oui
      if(indx.gt.maxrgl)then
        call dump1(termin,-pterm)
        return
      endif
      if(elemen(indx).lt.0)then   ! non-terminal
        ppile=ppile+1
        if(ppile.gt.mxpile) goto 9998
        pile(ppile)=-elemen(indx)
        goto 100
      elseif(elemen(indx).ge.0)then
c       terminaux ou pas de test (elemen(indx)=0)
        if(elemen(indx).ne.0)then
          if(pterm.lt.mxterm)then
            pterm=pterm+1
            termin(pterm)=elemen(indx)
          else
            call dump1(termin,pterm)
            termin(pterm)=elemen(indx)
          endif
        endif
      endif
200   continue
      flag(indx)=oui
      if(tscan(indx).eq.vrai)then
c         on trouve un scan , on arrete cette branche,
c         passe a la regle en sequence
          indx = indx + 1
          pile(ppile) = indx
          goto 100
      elseif(tscan(indx).lt.0)then
        ppile=ppile+1
        if(ppile.gt.mxpile)goto 9998
        pile(ppile)=pile(ppile-1)
        pile(ppile-1)=tscan(indx)
      endif
      if(tgoto(indx).eq.-1)then      ! retour FAUX
123     ppile=ppile-1
        if(ppile.le.0)goto 9999
        indx=pile(ppile)
        if(indx.le.0) then
          goto 123
         endif
        pile(ppile)=pile(ppile)+1
      elseif(tgoto(indx).eq.0)then  ! retour TRUE
234     ppile=ppile-1
        if(ppile.le.0)goto 9999
        indx=pile(ppile)
        if(indx.le.0) then
          goto 234
         endif
        goto 200  !  car on a deja analyse le champs elemen
      elseif(tgoto(indx).eq.-2)then  ! retour ERROR
345     ppile=ppile-1
        if(ppile.le.0)goto 9999
        indx=pile(ppile)
        if (indx.gt.0) then
          goto 345
        endif
        pile(ppile)=-indx
      else                          ! goto instruction
        pile(ppile)=tgoto(indx)
      endif
      goto 100
c
c
c
9999  continue
      print*,'future:underflow de la pile. On attend:'
      call dump1(termin,-pterm)
      return
c
c
9998  continue
      print*,'future:overflow de la pile'
      call dump1(termin,-pterm)
      end

