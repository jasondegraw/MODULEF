      real function lganal(action,buf,status,ptout)
      character*(*) buf
      integer status,ptout
          
      integer i
      include 'lgparam.ins'
      include 'actqnuexp.ins'
      save
      integer mxpile,ppile,type
      parameter (mxpile = 256)
      integer pile(mxpile),lgscan
      external action,lgscan,lgenac,lgqnux
      logical lgqnux
      character  ident*255
      integer lident
      integer e,vrai,instru
      real*8 x
      parameter (vrai = 0)
      logical retour,lgenac,debug
      include 'lgbouts_datas.ins'

        
      lganal=0.
      if(status.eq.ok.or.status.eq.error)then
        ppile = 1
        pile(1) = 1
        debug = .false.
        type = lgscan(-1,ident,lident,x,buf,status,ptout)
        retour = lgenac(-2,type,ident,lident,x,action,status,ptout)
      elseif(status.eq.init)then
        ppile = 1
        pile(1) = 1
        debug = .false.
        type = lgscan(-1,ident,lident,x,buf,status,ptout)
        retour = lgenac(-1,type,ident,lident,x,action,status,ptout)
      elseif(status.eq.suite)then
        type =  lgscan(0,ident,lident,x,buf,status,ptout)
        goto 99999
      endif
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
          call printy(
     +       'fatal erreur:  overflow de la pile de l''analyseur'       #FR
c    +       'fatal error:  analyser stack overflow'                    #GB
     +       ,ptout)
          status=error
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
         if(act(instru).eq.8999) then
            debug = .not.debug
            type = lgscan(5,ident,lident,x,buf,status,ptout)
         elseif(act(instru).eq.8993) then
            status = error
c            call printy('return lganal erreur ',ptout)
            return
         else
           retour = lgenac(abs(act(instru)),type,ident,lident,x,action
     +                        ,status,ptout)
           retour = retour .or. act(instru).ge.0
         endif
      endif
      if(retour) then
c       instruction vraie on fait le scan et le goto
c       1 ) le scan
        if(tscan(instru).eq.vrai) then
          type =  lgscan(0,ident,lident,x,buf,status,ptout)
          if(status.eq.suite)then
            return
          endif
        endif
      endif
99999   continue
      if(retour) then   ! pour ne pas entrer directement dans le  'if'
        if(tgoto(instru).gt.0) then
          instru = tgoto(instru)
        else
          retour = tgoto(instru).eq.0
          ppile = ppile - 1
          if(ppile.gt.0)  then
            goto 20
          else
            if(lgqnux(getexp,x,status,ptout))then
              if(abs(x).lt.1.d38)then
                lganal=x
              else
                lganal=sign(1.d38,x)
              endif
              status=ok
            else
              status=error
            endif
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
