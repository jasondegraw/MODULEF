      logical function analy1(action,token,ptbut)
      external action
      logical action
      integer token,ptbut
c=============================================================================
      save
      integer ppile,mxpile
      parameter (mxpile = 256)
      integer pile(mxpile)
c
c      action syntactique a quatre champs: elemen,act,tgoto,tscan
c     elemen >0 terminal
c            =0 chaine vide
c            <0 non terminal
c     act =0 rien faire
c         >0 numero d'action
c     tgoto =-1 retour faux
c           =0  retour vrais
c           >0  adresse de la transition suivante
c     tscan =0 on scan
c           =1 on ne scan pas
c
c     pile =pile des adresses des transitions (sommet =transition couran
c     ppile =pointeur courant du niveau de pile
c     action =subroutine des actions
c     scan =subroutine de scan
c
c     tables d'analyses
      integer i
c=======================================================================
      integer on_scan,indx
      parameter(on_scan=0)
      logical result
      integer vrais
      parameter(vrais=1)
      include 'action_datas.ins'
c
c
c     
      if(token.eq.0) then
c       teste si c'est la premiere fois que l'on rentre dans l'analyseur
c       ----------------------------------------------------------------
c       init des actions  (action -1)
        ppile=1
        pile(ppile)=1
        result=action(-1,ptbut)
      else
        goto 10000   ! car on a quite analy1 sur le scan, il faut donc reprendre
      endif          ! l'analyse apres le scan 
c
100   continue
      indx=pile(ppile)
      if(elemen(indx).lt.0)then   ! non-terminal
        ppile=ppile+1
        if(ppile.gt.mxpile)goto 9998
        pile(ppile)=-elemen(indx)
        goto 100
      elseif(elemen(indx).ne.token .and. elemen(indx).ne.0)then
        pile(ppile)=pile(ppile)+1
        goto 100
      endif
200   continue
      if(act(indx).gt.0)then
        result=action(act(indx),ptbut)
      elseif(act(indx).lt.0)then   ! predicat
        if (.not.action(abs(act(indx)),ptbut))then   
          pile(ppile)=pile(ppile)+1
          goto 100
        endif
      endif
      if(tscan(indx).eq.on_scan)then
c        call future(pile,ppile,mxpile,indx
c     +           ,maxrgl,elemen,act,tgoto,tscan)
         analy1=.true.
         return
      elseif(tscan(indx).lt.0)then   ! definition du traitement des erreur
        ppile=ppile+1
        if(ppile.gt.mxpile)goto 9998
        pile(ppile)=pile(ppile-1)
        pile(ppile-1)=tscan(indx)
      endif
10000 continue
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
9999  continue
      print*,'analy1:underflow de la pile'
      analy1=.true.
      ppile = 1
      pile(ppile) = 1
      return
c
c
9998  continue
      print*,'analy1:overflow de la pile'
      analy1=.false.
      ppile = 1
      pile(ppile) = 1
      end
 
