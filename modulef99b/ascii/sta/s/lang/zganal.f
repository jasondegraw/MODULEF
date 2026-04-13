c      integer function zganal(pile,debutg,action,p,ppile,scan
c     &  ,gener,sizgen,mem,rmem,dmem,sizmem,carte)
c      integer p,ppile,sizmem,sizgen
c      integer pile(p),debutg,action
c      character*131 carte
c      integer gener(sizgen),mem(sizmem)
c      real rmem(sizmem)
c      double precision dmem(sizmem/2)
c      external action,scan
c      integer action
c      save
c
c      include 'zgparam.ins'
cc
cc     analys en underflow, renvoie la derniere valeur de action
cc
cc     elemen(ind) >0 terminal
cc            =0 chaine vide
cc            <0 non terminal
cc     act =0 rien faire
cc         >0 numero d'action
cc         <0 action predicat on testera son resultat
cc     tgoto(ind) =-1 retour faux
cc           =0  retour vrais
cc           >0  adresse de la transition suivante
cc     tscan(ind) =0 on scan
cc           =1 on ne scan pas
cc
cc     pile =pile des adresses des transitions (sommet =transition couran
cc     ppile =pointeur courant du niveau de pile
cc     action =subroutine des actions
cc     scan =subroutine de scan
cc
cc
c      integer e,i,token,instru
c      logical retour
c
cc
c      include 'zg_datas.ins'
c      
c      instru=pile(ppile)
c      if(instru.eq.1)then
c        i=action(-1,gener,sizgen,mem,rmem,dmem,sizmem)
c        token=-1
c      endif
c      if(token.eq.0)then
c        goto 1000
c      endif
c10    continue
c      e = elemen(pile(ppile))
c      if(e.ge.0) then
cc       terminaux ou pas de test (e=0)
c        retour = e.eq.0.or.e.eq.token
c      elseif(e.lt.0) then
cc       non terminal
c        if(ppile.lt.p) then
c          ppile = ppile + 1
c          pile(ppile) = -e
c          goto 10
c        else
c          print *,' overflow de la pile de l''analyseur'
c          zganal = 1
c          return
c        endif
c      endif
cc     on interprete la suite des autres champs action tscan tgoto 
cc      si retour est vrais
cc
cc       branchement en retour de non terminal 
c20    continue
c      instru = pile(ppile)
cc     action
c      if(retour.and.act(instru).ne.0) then
c         i=action(abs(act(instru)),gener,sizgen,mem,rmem,dmem,sizmem)
c         if(act(instru).lt.0) then
c           retour = i.eq.vrais
c         endif
c      endif
c1000  continue
c      if(retour) then
cc       instruction vraie on fait le scan et le goto
cc       1 ) le scan  (tscan=0 si scan )
c        if(tscan(instru).eq.0) then
cc          print*,'%%%%%%%%%%  APRES LE TOKEN "',token,'"  ON ATTEND:'
cc          call future(pile,ppile,p,instru
cc     +           ,maxrgl,elemen,act,tgoto,tscan)
c          call scan(token,carte)
c          if(token.eq.0)then
c            return
c          endif
c        endif
c        if(tgoto(instru).gt.0)then
c          instru = tgoto(instru)
c        else
c          retour = tgoto(instru).eq.0
c          ppile = ppile - 1
c          if(ppile.gt.0)  then
c            goto 20
c          else
c            zganal = 0
c            print *,' underflow de la pile de l''analyseur'
c            return
c          endif
c        endif  
c      else
cc       instruction fausse: on passe en sequence
c        instru = instru + 1
c      endif
c      pile(ppile) = instru
c      goto 10
c      end          
c


      integer function zganal(pile,debutg,action,mxpile,ppile,scan
     &  ,gener,sizgen,mem,rmem,dmem,sizmem,carte)
      integer sizmem,sizgen
      external action,scan
      integer mxpile,ppile
      integer pile(mxpile),debutg,action
      character*131 carte
      integer gener(sizgen),mem(sizmem)
      real rmem(sizmem)
      double precision dmem(sizmem/2)
      save
c
c     analys en underflow, renvoie la derniere valeur de action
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
      include 'zgparam.ins'
      integer vrai,indx,token,i
      parameter(vrai=0)
      include 'zg_datas.ins'
c
c     
      zganal = 0
      indx=pile(ppile)
      if(indx.eq.1)then
c       init des actions  (action -1)
        i=action(-1,gener,sizgen,mem,rmem,dmem,sizmem)
        token=-1
      endif
      if(token.eq.0)then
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
        i=action(abs(act(indx)),gener,sizgen,mem,rmem,dmem,sizmem)
      elseif(act(indx).lt.0)then   ! predicat
        i=action(abs(act(indx)),gener,sizgen,mem,rmem,dmem,sizmem)
c        print*,'retour predicat ',i,'   true=1'
        if(i.ne.1)then
          pile(ppile)=pile(ppile)+1
          goto 100
        endif
      endif
10000 continue
      if(tscan(indx).eq.vrai)then
c        call future(pile,ppile,mxpile,indx
c     +           ,maxrgl,elemen,act,tgoto,tscan)
        call scan(token,carte)
        if(token.eq.0)then
          return
        endif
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
      print*,'analyg:underflow de la pile'
      zganal = 0
      return
c
c
9998  continue
      print*,'analyg:overflow de la pile'
      zganal = 1
      end

