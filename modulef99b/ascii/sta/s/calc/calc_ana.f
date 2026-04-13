C -------------------------------------------------------   
C genere avec CPP a partir de  
C cd //sandre/udd/modulef/ascii/com/calculette; make  
C et de calc/lg_datas.ins calc/lg_mots_cles.ins  
C -------------------------------------------------------   

      integer function calc_ana(action,scan)
      external action,scan
      logical action
      integer scan
      save
      integer mxpile,ppile,type
      parameter (mxpile = 256)
      integer pile(mxpile)
      character  ident*255
      integer lident
      integer e,i,vrai,instru
      real*8 x
      parameter (vrai = 0)
      logical retour,debug
      logical genact
      external genact
      include 'calc_datas.ins'

      ppile = 1
      pile(1) = 1
      debug = .false.
      type = scan(-1,ident,lident,x)
      retour = genact(-1,type,ident,lident,x,action,scan)
10    continue
      e = elemen(pile(ppile))
c      if(debug) print *,ppile,'element = ',e,'; retour=',retour
      if(e.ge.0) then
c       terminaux ou pas de test (e=0)
        retour = e.eq.0.or.e.eq.type
      elseif(e.lt.0) then
c       non terminal
        if(ppile.lt.mxpile) then
          ppile = ppile + 1
          pile(ppile) = -e
          if(debug) print *,' niveau = ',ppile,'element=',e
          goto 10
        else
          print *,'fatal erreur:  overflow de la pile de l''analyseur'
          calc_ana = 1
          return
        endif
      endif
c     on interprete la suite des autres champs action tscan tgoto
c      si retour est vrais
c----------------------------------------------------------------
c       branchement en retour de non terminal
20    continue
      instru = pile(ppile)
c      if(debug) print *,ppile,'instru =',instru
c     +        ,'; retour=',retour,' action=',act(instru)
c     +        ,'scan=',tscan(instru)
c     action
      if(retour.and.act(instru).ne.0) then
         if(act(instru).eq.8999) then
            debug = .not.debug
            type = scan(5,ident,lident,x)
         else
           retour = genact (abs(act(instru)),type,ident,lident,x
     +                          ,action,scan)
           retour = retour .or. act(instru).ge.0
         endif
      endif
      if(retour) then
c       instruction vraie on fait le scan et le goto
c       1 ) le scan
        if(tscan(instru).eq.vrai) then
          type =  scan(0,ident,lident,x)
        endif
        if(tgoto(instru).gt.0) then
          instru = tgoto(instru)
        else
          retour = tgoto(instru).eq.0
          ppile = ppile - 1
          if(debug) print *,' retour ',ppile,retour
          if(ppile.gt.0)  then
            goto 20
          else
            calc_ana = 0
c            print *,'sortie de l''analyseur'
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
