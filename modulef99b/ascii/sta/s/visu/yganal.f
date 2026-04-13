      logical function yganal(pile,debutg,action,mxpile,ppile,scan
     +  ,reflex ,gener,sizgen,mem,rmem,dmem,sizmem,carte,infile,outfilx)
      integer sizmem,sizgen,infile
      external action,scan,reflex
      integer mxpile,ppile,outfilx
      integer pile(mxpile),debutg
      logical action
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
      include 'td2d_params.ins'
      integer on_scan,indx,token,i,ptbut
      logical result
      parameter(on_scan=0)
c     tables d'analyses
      include 'yg_datas.ins'
      data token /-1/
      data ptbut/0/
c      

      indx=pile(ppile)
      if(indx.le.1)then
c       init des actions  (action -1)
        result=action(-1,gener,sizgen,mem,rmem,dmem,sizmem,ptbut,token)
        token=-1
      endif
      if(token.eq.0)then
        goto 10000   ! car on a quite analy1 sur le scan, il faut donc reprendre
      endif          ! l'analyse apres le scan 
c
100   continue
      indx=pile(ppile)
c      print*,'indx=',indx,' ppile=',ppile,' token=',token
c     +    ,' elemen',elemen(indx)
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
        result=action(abs(act(indx)),gener,sizgen,mem,rmem,dmem,sizmem
     +                                                  ,ptbut,token)
      elseif(act(indx).lt.0)then   ! predicat
        result=action(abs(act(indx)),gener,sizgen,mem,rmem,dmem,sizmem
     +                                                  ,ptbut,token)
        if(.not.result)then
          pile(ppile)=pile(ppile)+1
          goto 100
        endif
      endif
10000 continue
      if(tscan(indx).eq.on_scan)then
c        call future(pile,ppile,mxpile,indx
c     +           ,maxrgl,elemen,act,tgoto,tscan)
        if(infile.eq.oui)then   ! scan du texte
          call scan(token,carte)
          if(token.eq.0)then
            yganal = .true.
            return
          endif
        else                    ! scan des boutons
          call scnbut(token,ptbut,reflex,outfilx)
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
      print*,'yganal:underflow de la pile'
      yganal = .true.
      return
c
c
9998  continue
      print*,'yganal:overflow de la pile'
      yganal = .false.
      end

