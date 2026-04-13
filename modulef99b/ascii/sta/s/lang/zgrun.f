      subroutine zgrun(gener,sizgen,mem,rmem,dmem,sizmem,start)  
      integer sizgen,sizmem,start
      integer gener(sizgen),mem(sizmem)
      real    rmem(sizmem)   
      double precision dmem(sizmem/2)
      include 'zgcommon.ins'
c================================================================
c          pour le wait
      integer second
cd      integer*2 clock(3)
      character iobuf*131
      character forma*8
c================================================================
      external zgcode,zgtype,iinfo,dinfo,rinfo
      external zgnumm  
      character*12 zgcode
      character*8  zgtype
      logical zgnumm
      integer iinfo
      real rinfo
      double precision dinfo
c================================================================
      integer nbindi,nbpara,n,nufonc,idep,iretur,long,iost,ic
      integer ityp
c================================================================
      integer stack(mxstk),ptstk
      real rstack(mxstk)
      double precision dstack(mxstk)
c     type de l'information en pile
      integer typstk(mxstk)
c     debut et fin des sous chaines
      integer debstr(mxstk),finstr(mxstk)
      integer i,j,k,l,pt,codop,typ,indic,debdyn,ia
      integer deb1,fin1,deb2,fin2,l1,l2,result
      logical debug
c      parameter(debug=.false.)
      character*1 indir
c     index d'impression
      integer indx      
c     etiq logique d'impression
      integer ioetiq
      character*255 namfil
      double precision signee
      integer etiq_err,etiq_end
c
      print*,' .......INTERPRETATION.......',start
c
c      debug=.true.
      debug=.false.
      print*,'  ## debut=',gener(1),' taille genere=',gener(2)
     +               ,'<=',sizgen,' start=',start
      print*,'  ## memoire totale=',sizmem
      print*,'  ## memoire statique=',mem(1),'<=',sizmem
      debdyn=mem(1)+1
      print*,'  ## memoire dynamique=',sizmem-debdyn
      if(sizmem-debdyn.lt.10)then
        print*,' ABANDON DU RUN CAR PAS ASSER DE MEMOIRE DYNAMIQUE'
     +         ,sizmem-debdyn,' < 10'
        return
      endif
      print*,'  ## debut de la memoire dynamique',debdyn
c     on met un allocateur dans la memoire dynamique
      call aldyin(mem(debdyn),sizmem-debdyn-1)
      
      if(debug)call aldyimc(mem(debdyn))

c      print*,'      buf='
c      k=1
c      do i=1,(gener(2)-1)/20 +1
c        print*,'  ##',(gener(j),j=k,min(k+19,gener(2)))
c        k=k+20
c      enddo
c     
      if(mem(1).gt.sizmem)then
        print*,' RETOUR CAR PAS ASSER DE MEMOIRE',mem(1),' > ',sizmem
        return
      endif
      indx=1
      ptstk=0
      if(start.gt.gener(1))then
        pt=start
      else
        pt=gener(1)
      endif
      ioetiq=5
      do i=1,mxstk
        debstr(i)=0
        finstr(i)=-1
      enddo


10000 continue
      if(pt.gt.gener(2))then
        print*,' RETOUR CAR FIN DU BUFFER DE GENERATION'
        print*,' PTSTK=',ptstk,' PT=',pt
        start=pt
        return
      elseif(pt.lt.1)then
        print*,' ERREUR COMPTEUR ORDINAL FOLKLO :',pt,' RETOUR'
        return
      elseif(ptstk.lt.0)then
         print*,' ERREUR: UNDERFLOW DE STACK: PTSTK=',ptstk
         print*,' VERS L''INSTRUCTION GENEREE NUMERO: ',pt-2
         return
      endif
c      if(pt.ge.1.or.pt.le.-1)then
c        print*,'  ## pt=',pt,' gener(pt)=',gener(pt)
c        print*,'  ## ptstk=',ptstk
c        print*,'  ## stack=',(stack(i),i=1,ptstk)
c        print*,'  ## rstack=',(rstack(i),i=1,ptstk)
c        print*,'  ## mem=',(mem(i),i=1,10)
c        print*,'  ## mem=',(mem(i),i=11,20)
c        print*,'  ## rmem=',(rmem(i),i=1,10)
c        print*,'  ## rmem=',(rmem(i),i=11,20)
c      endif
      indir=' '
      if(gener(pt).lt.0)then
        indir='*'
      endif
      codop=mod(abs(gener(pt)),1000)
      typ=(abs(gener(pt))-codop)/1000
      if(debug)
     + print*,'#####PT=',pt,'    ',indir,'[',zgcode(gener(pt)),']   '
     +      ,zgtype(gener(pt)),' ptstk=',ptstk

      if(codop.eq.0)then
        pt=pt+1
        goto 10000
      endif

      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23
     + ,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44
     + ,45,46,47,48,49,50
     +),codop
      print*,'####ERREUR CODOP INCONNU ',gener(pt),' EN ',pt
      print*,'   ##PT=',pt,'    ',indir,'[',zgcode(gener(pt)),']   '
     +      ,zgtype(gener(pt)),' ptstk=',ptstk
      return
c
1     continue
      if(debug)print*,' *## add1'
      pt=pt+1
      goto 10000
c
c
2     continue
      if(debug)print*,' *## sub1'
      if(typstk(ptstk).eq.entier)then
        stack(ptstk)=-stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk)=-rstack(ptstk)
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=-dstack(ptstk)
      else
        print*,'ERREUR SUB1 TYP INCONNU',typstk(ptstk)
      endif
      pt=pt+1
      goto 10000
c
c
3     continue
      if(debug)print*,' *## add2'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=stack(ptstk-1)+stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=rstack(ptstk-1)+rstack(ptstk)
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-1)=dstack(ptstk-1)+dstack(ptstk)
      else
        print*,'ERREUR ADD2 TYP INCONNU',typstk(ptstk)
      endif
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
c
c
4     continue
      if(debug)print*,' *## sub2'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=stack(ptstk-1)-stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=rstack(ptstk-1)-rstack(ptstk)
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-1)=dstack(ptstk-1)-dstack(ptstk)
      else
        print*,'ERREUR SUB2 TYP INCONNU',typstk(ptstk)
      endif
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
c
c
5     continue
      if(debug)print*,' *## mul'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=stack(ptstk-1)*stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=rstack(ptstk-1)*rstack(ptstk)
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-1)=dstack(ptstk-1)*dstack(ptstk)
      else
        print*,'ERREUR MUL TYP INCONNU',typstk(ptstk)
      endif
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
c
c
6     continue
      if(debug)print*,' *## div'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk).ne.0)then
          stack(ptstk-1)=stack(ptstk-1)/stack(ptstk)
        else
          print*,'ZGRUN: division par ZERO'
          stack(ptstk-1)=sign(iinfo('GRAND'),stack(ptstk-1))
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk).ne.0.)then
          rstack(ptstk-1)=rstack(ptstk-1)/rstack(ptstk)
        else
          print*,'ZGRUN: division par ZERO'
          rstack(ptstk-1)=sign(rinfo('GRAND'),rstack(ptstk-1))
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk).ne.0.d00)then
          dstack(ptstk-1)=dstack(ptstk-1)/dstack(ptstk)
        else
          print*,'ZGRUN: division par ZERO'
          dstack(ptstk-1)=sign(dinfo('GRAND'),dstack(ptstk-1))
        endif
      else
        print*,'ERREUR DIV TYP INCONNU',typstk(ptstk)
      endif
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
c
c
7     continue
      if(debug)print*,' *## expp',typstk(ptstk),rstack(ptstk-1)
      if(typstk(ptstk).eq.entier)then
        if(typstk(ptstk-1).eq.entier)then
          stack(ptstk-1)=stack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.reel)then
          rstack(ptstk-1)=rstack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.double)then
          dstack(ptstk-1)=dstack(ptstk-1)**stack(ptstk)
        else
          print*,'ERREUR EXP TYP INCONNU',typstk(ptstk)
        endif
      else
        call zgupty(typstk,stack,rstack,dstack,ptstk)
        if(typstk(ptstk-1).eq.entier)then
          stack(ptstk-1)=stack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.reel)then
          rstack(ptstk-1)=sign(1.,rstack(ptstk-1))*
     +          abs(rstack(ptstk-1))**rstack(ptstk)
        elseif(typstk(ptstk-1).eq.double)then
          dstack(ptstk-1)=sign(1.d0,dstack(ptstk-1))*
     +          abs(dstack(ptstk-1))**dstack(ptstk)
        else
          print*,'ERREUR EXP TYP INCONNU',typstk(ptstk)
        endif
      endif
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
c
c
8     continue
c     debug=.true.
      if(debug)then
        print*,' *## egal',stack(ptstk),stack(ptstk-1)
     +              ,' typ=',typstk(ptstk)
        print*,'       rstack(ptstk-1)=',rstack(ptstk-1)
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
        debstr(ptstk-1)=0
        finstr(ptstk-1)=-1
      endif
      if(typstk(ptstk).eq.entier.or.typstk(ptstk).eq.fentier)then
        mem(stack(ptstk-1))=stack(ptstk)
        if(debug)print*,' *##     ival=',stack(ptstk)
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        rmem(stack(ptstk-1))=rstack(ptstk)
        if(debug)print*,' *##     rval=',rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        dmem(stack(ptstk-1)/2+1)=dstack(ptstk)
        if(debug)print*,' *##     dval=',dstack(ptstk)
      elseif(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debug)then
          print*,' *##    chaine=',stack(ptstk)
     +                 ,' id',stack(ptstk-1)
          print*,'      droite=',mem(stack(ptstk))
          print*,'      gauche=',mem(stack(ptstk-1))
          print*,'      debstr=',debstr(ptstk)
          print*,'      finstr=',finstr(ptstk)
          print*,'      debstr(-1)=',debstr(ptstk-1)
          print*,'      finstr(-1)=',finstr(ptstk-1)
        endif
cxc       affecte la taille 
cx        mem(stack(ptstk-1))=mem(stack(ptstk))
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        if(debstr(ptstk-1).le.finstr(ptstk-1))then
          deb2=debstr(ptstk-1)
          fin2=finstr(ptstk-1)
        else
          deb2=1
          fin2=mem(stack(ptstk-1))
        endif
        j=deb2
        do i=deb1,fin1
           if(debug)then
             print*,'   adresse droite:',stack(ptstk)
             print*,'   adresse gauche:',stack(ptstk-1)+deb2
             print*,'    ',i,'    ',mem(stack(ptstk)+i),'      '
     +           ,char(mem(stack(ptstk)+i))
           endif
           if(j.le.fin2)then
             mem(stack(ptstk-1)+j)=mem(stack(ptstk)+i)
           endif
           j = j + 1
        enddo
        do i=j,fin2    ! on complete la fin par des blancs
          mem(stack(ptstk-1)+i)=ichar(' ')
        enddo
        debstr(ptstk)=0
        finstr(ptstk)=-1
        debstr(ptstk-1)=0
        finstr(ptstk-1)=-1
c       liberation si necessaire ( si les chaines etaient en zone dynamique)
        if(stack(ptstk).gt.debdyn)then
          j=stack(ptstk)-debdyn+1
          call aldydl(mem(debdyn),j)
        endif
      else
        print*,'ERREUR EGAL TYP INCONNU',typstk(ptstk)
      endif
      ptstk=ptstk-2
      pt=pt+1
c      debug=.false.
      goto 10000
c
c
9     continue
      if(debug)print*,' *## ou'
      if(stack(ptstk-1).ne.non.or.stack(ptstk).ne.non)then
        stack(ptstk-1)=oui
      else
        stack(ptstk-1)=non
      endif
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
10    continue
      if(debug)print*,' *## et'
      if(stack(ptstk-1).ne.non.and.stack(ptstk).ne.non)then
        stack(ptstk-1)=oui
      else
        stack(ptstk-1)=non
      endif
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
11    continue
      if(debug)print*,' *## lt'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk-1).lt.stack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk-1).lt.rstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk-1).lt.dstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      endif
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
12    continue
      if(debug)print*,' *## gt'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk-1).gt.stack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk-1).gt.rstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk-1).gt.dstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      endif
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
13    continue
      if(debug)print*,' *## eq'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
        debstr(ptstk-1)=0
        finstr(ptstk-1)=-1
      endif
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk-1).eq.stack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk-1).eq.rstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk-1).eq.dstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.chaine)then
        if(debug)then
          print*,'      debstr=',debstr(ptstk)
          print*,'      finstr=',finstr(ptstk)
          print*,'      debstr(-1)=',debstr(ptstk-1)
          print*,'      finstr(-1)=',finstr(ptstk-1)
        endif
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        if(debstr(ptstk-1).le.finstr(ptstk-1))then
          deb2=debstr(ptstk-1)
          fin2=finstr(ptstk-1)
        else
          deb2=1
          fin2=mem(stack(ptstk-1))
        endif
        result=oui
        j=deb2
        do i=deb1,fin1
          if(j.le.fin2)then
            if(mem(stack(ptstk)+i).ne.mem(stack(ptstk-1)+j))then
              result=non
              goto 1300
            endif
          endif
          j=j+1
        enddo
        do i=j,fin2
          if(mem(stack(ptstk)+i).ne.ichar(' '))then
            result=non
            goto 1300
          endif
        enddo
1300    continue
        stack(ptstk-1)=result
      endif
      if(debug)print*,'  "EQ"  renvoie:',stack(ptstk-1)
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
14    continue
      if(debug)print*,' *## ge'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk-1).ge.stack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk-1).ge.rstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk-1).ge.dstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      endif
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
15    continue
      if(debug)print*,' *## le'
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk-1).le.stack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk-1).le.rstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk-1).le.dstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      endif
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
16    continue
      if(debug)print*,' *## not ',stack(ptstk),rstack(ptstk)
     +      ,' type=',typstk(ptstk)
      if(stack(ptstk).ne.non)then
        stack(ptstk)=non
      else
        stack(ptstk)=oui
      endif
      pt=pt+1
      goto 10000
c
c
17    continue
c     [pushid]
      if(debug)print*,' *## push_id ',indir,' adresse',gener(pt+1)
     +        ,' type=',typ
      pt=pt+1
      ptstk=ptstk+1
      if(ptstk.gt.mxstk)then
        print*,'PUSHID:OVERFLOW DE STACK ',ptstk
        print*,'A L''INSTRUCTION NUMERO: ',pt-1
        return
      endif
      if(indir.eq.'*')then
c       indirection
        if(typ.eq.entier.or.typ.eq.fentier)then
          if(debug)print*,' *##       valeur:',mem(mem(gener(pt)))
          stack(ptstk)=mem(mem(gener(pt)))
        elseif(typ.eq.bool.or.typ.eq.fbool)then
          if(debug)print*,' *##       valeur:',mem(mem(gener(pt)))
          stack(ptstk)=mem(mem(gener(pt)))
        elseif(typ.eq.reel.or.typ.eq.freel)then
          if(debug)print*,' *##       valeur:',rmem(mem(gener(pt)))
          rstack(ptstk)=rmem(mem(gener(pt)))
        elseif(typ.eq.double.or.typ.eq.fdouble)then
          if(debug)print*,' *##       valeur:',dmem(mem(gener(pt))/2+1)
          dstack(ptstk)=dmem(mem(gener(pt))/2+1)
        elseif(typ.eq.chaine.or.typ.eq.fchaine)then
          if(debug)then
            print*,pt,' *push_id_chaine  gener=',gener(pt)
            print*,'     mem=',mem(gener(pt))
            print*,'        debstr=',debstr(ptstk)
            print*,'        finstr=',finstr(ptstk)
          endif
          stack(ptstk)=mem(gener(pt))
          if(debstr(ptstk).gt.finstr(ptstk))then
            debstr(ptstk)=1
            finstr(ptstk)=mem(stack(ptstk))
          endif
          if(debug)then
            print*,'      resolu  debstr=',debstr(ptstk)
            print*,'      resolu  finstr=',finstr(ptstk)
          endif
        elseif(typ.eq.adress)then
          if(debug)print*,pt,' *push_id_adresse  gener=',gener(pt)
          if(debug)print*,'     mem=',mem(gener(pt))
          stack(ptstk)=mem(gener(pt))
        else
          print*,pt,' *[PUSH_ID]  TYP INCONNU',typ
        endif 
      else
c       adressage normal
        if(typ.eq.entier.or.typ.eq.fentier)then
          if(debug)print*,' *##       valeur:',mem(gener(pt))
          stack(ptstk)=mem(gener(pt))
        elseif(typ.eq.bool.or.typ.eq.fbool)then
          if(debug)print*,' *##       valeur:',mem(gener(pt))
          stack(ptstk)=mem(gener(pt))
        elseif(typ.eq.reel.or.typ.eq.freel)then
          if(debug)print*,' *##       valeur:',rmem(gener(pt))
          rstack(ptstk)=rmem(gener(pt))
        elseif(typ.eq.double.or.typ.eq.fdouble)then
          if(debug)print*,' *##       valeur:',dmem(gener(pt)/2+1)
          dstack(ptstk)=dmem(gener(pt)/2+1)
        elseif(typ.eq.chaine.or.typ.eq.fchaine)then
          if(debug)then
            print*,'     ',pt,' push_id_chaine  gener=',gener(pt)
            print*,'        debstr=',debstr(ptstk)
            print*,'        finstr=',finstr(ptstk)
          endif
          stack(ptstk)=gener(pt)
          if(debstr(ptstk).gt.finstr(ptstk))then
            debstr(ptstk)=1
            finstr(ptstk)=mem(stack(ptstk))
          endif
          if(debug)then
            print*,'             adresse=',stack(ptstk)
            print*,'      resolu  debstr=',debstr(ptstk)
            print*,'      resolu  finstr=',finstr(ptstk)
          endif
        elseif(typ.eq.adress)then
          if(debug)print*,pt,' push_id_adresse  gener=',gener(pt)
          stack(ptstk)=gener(pt)
        else
          print*,pt,' [PUSH_ID] TYP INCONNU',typ
        endif 
      endif
      typstk(ptstk)=typ
      pt=pt+1
      goto 10000
c
c
18    continue
      print*,pt,'ERREUR INTERP CODOP 18 INEXISTANT'
      stop
      goto 10000
c
c
19    continue
      if(debug)print*,' *## if_not_goto ',gener(pt+1)
      if(typstk(ptstk).eq.reel)then
        stack(ptstk)=rstack(ptstk)
        typstk(ptstk)=bool
      elseif(typstk(ptstk).eq.double)then
        stack(ptstk)=dstack(ptstk)
        typstk(ptstk)=bool
      endif
      if(stack(ptstk).ne.non)then
        pt=pt+2
      elseif(stack(ptstk).eq.non)then
        pt=gener(pt+1)
      endif
      ptstk=ptstk-1
      goto 10000
c
c
20    continue
      if(debug)print*,' *## goto ',gener(pt+1)
      pt=pt+1
      if(indir.eq.'*')then
        pt=mem(gener(pt))
      else
        pt=gener(pt)
      endif
      goto 10000
c
c
21    continue
c     [foncin]
      if(debug)
     + print*,' *## fonction_interne nombre de parametres=',gener(pt+1)
     + ,' numero de la fonction=',gener(pt+2)-500
     + ,' ptstk=',ptstk
      pt=pt+1
      nbpara=gener(pt)
      pt=pt+1
      nufonc=gener(pt)
      goto(2101,2102,2103,2104,2105,2106,2107,2108,2109,2110,2111,2112
     &    ,2113,2114,2115,2116,2117,2118,2119,2120,2121,2122,2123,2124
     &    ,2125),nufonc-500
      print*,'ERROR  FONCTION INTERNE INCONNUE:',nufonc
      return
c
2101  continue
c     sinus
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=sin(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-nbpara+1)=sin(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=sin(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2102  continue
c     cosinus
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=cos(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-nbpara+1)=cos(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=cos(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2103  continue
c     tangente
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=tan(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-nbpara+1)=tan(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=tan(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2104  continue
c     arc_tangente
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=atan(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-nbpara+1)=atan(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=atan(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2105  continue
c     arc_tangente_2
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=
     +           atan2(float(stack(ptstk-1)),float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-nbpara+1)=atan2(rstack(ptstk-1),rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=atan2(dstack(ptstk-1),dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2106  continue
c     exp
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk)=min(max(stack(ptstk),-89),89)
        rstack(ptstk)=exp(rstack(ptstk))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk)=min(max(rstack(ptstk),-89.),89.)
        rstack(ptstk)=exp(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=min(max(dstack(ptstk),-300.d00),300.d00)
        dstack(ptstk)=exp(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=reel
      goto 21999

2107  continue
c     log
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk).lt.0)then
          print*,' *##  attention dans log param <0'
        endif
        rstack(ptstk)=log(float(abs(stack(ptstk))))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk).lt.0)then
          print*,' *##  attention dans log param <0'
        endif
        rstack(ptstk)=log(abs(rstack(ptstk)))
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk).lt.0)then
          print*,' *##  attention dans log param <0'
        endif
        dstack(ptstk)=log(abs(dstack(ptstk)))
      endif
      ptstk=ptstk-nbpara+1   
      typstk(ptstk)=reel
      goto 21999

2108  continue
c     log10
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk).lt.0)then
          print*,' *##  attention dans log10 param <0'
        endif
        rstack(ptstk)=log10(float(abs(stack(ptstk))))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk).lt.0)then
          print*,' *##  attention dans log10 param <0'
        endif
        rstack(ptstk)=log10(abs(rstack(ptstk)))
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk).lt.0)then
          print*,' *##  attention dans log10 param <0'
        endif
        dstack(ptstk)=log10(abs(dstack(ptstk)))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2109  continue
c     sqrt
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk).lt.0)then
          print*,' *##  attention dans sqrt param <0'
        endif
        rstack(ptstk)=sqrt(float(abs(stack(ptstk))))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk).lt.0)then
          print*,' *##  attention dans sqrt param <0'
        endif
        rstack(ptstk)=sqrt(abs(rstack(ptstk)))
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk).lt.0)then
          print*,' *##  attention dans sqrt param <0'
        endif
        dstack(ptstk)=sqrt(abs(dstack(ptstk)))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2110  continue
c     mod
      call zgupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=mod(stack(ptstk-1),stack(ptstk))
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=mod(rstack(ptstk-1),rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-1)=mod(dstack(ptstk-1),dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2111  continue
c     abs
      if(typstk(ptstk).eq.entier)then
        stack(ptstk)=abs(stack(ptstk))
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk)=abs(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=abs(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2112  continue
c     sign
      if(typstk(ptstk).eq.entier)then
        stack(ptstk)=sign(1,stack(ptstk))
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk)=sign(1.,rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=sign(1.d00,dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2113  continue
c     int
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=dstack(ptstk)
      endif
      typstk(ptstk)=entier
      ptstk=ptstk-nbpara+1
      goto 21999

2114  continue
c     nint
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        stack(ptstk)=nint(rstack(ptstk))
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=nint(dstack(ptstk))
      endif
      typstk(ptstk)=entier
      ptstk=ptstk-nbpara+1
      goto 21999

2115  continue
c     min
      do i=1,nbpara-1
        call zgupty(typstk,stack,rstack,dstack,ptstk-nbpara+i+1)
        if(typstk(ptstk).eq.entier)then
          stack(ptstk-nbpara+1)=
     &    min(stack(ptstk-nbpara+1),stack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.reel)then
          rstack(ptstk-nbpara+1)=
     &    min(rstack(ptstk-nbpara+1),rstack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.double)then
          dstack(ptstk-nbpara+1)=
     &    min(dstack(ptstk-nbpara+1),dstack(ptstk-nbpara+i+1))
        endif
      enddo
      ptstk=ptstk-nbpara+1
      goto 21999

2116  continue
c     max
      do i=1,nbpara-1
        call zgupty(typstk,stack,rstack,dstack,ptstk-nbpara+i+1)
        if(typstk(ptstk).eq.entier)then
          stack(ptstk-nbpara+1)=
     &    max(stack(ptstk-nbpara+1),stack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.reel)then
          rstack(ptstk-nbpara+1)=
     &    max(rstack(ptstk-nbpara+1),rstack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.double)then
          dstack(ptstk-nbpara+1)=
     &    max(dstack(ptstk-nbpara+1),dstack(ptstk-nbpara+i+1))
        endif
      enddo
      ptstk=ptstk-nbpara+1
      goto 21999

2117  continue
c     float
      if(typstk(ptstk).eq.entier.or.typstk(ptstk).eq.fentier)then
        rstack(ptstk)=stack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        rstack(ptstk)=dstack(ptstk)
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=reel
      goto 21999

2118  continue
c     dble
      if(typstk(ptstk).eq.entier.or.typstk(ptstk).eq.fentier)then
        dstack(ptstk)=stack(ptstk)
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        dstack(ptstk)=rstack(ptstk)
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=double
      goto 21999

2119  continue
c     aint
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        rstack(ptstk)=aint(rstack(ptstk))
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        dstack(ptstk)=aint(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=reel
      goto 21999

2120  continue
c     anint
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        rstack(ptstk)=anint(rstack(ptstk))
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        dstack(ptstk)=anint(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=reel
      goto 21999

2121  continue
c     bool
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=dstack(ptstk)
      endif
      if(stack(ptstk).ne.faux)then
        stack(ptstk)=vrais
      else
        stack(ptstk)=faux
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=entier
      goto 21999

2122  continue
c     char
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=dstack(ptstk)
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=chaine
      goto 21999

2123  continue
c     ichar
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=entier
      goto 21999

2124  continue
c     len
      if(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        stack(ptstk)=mem(stack(ptstk))
        typstk(ptstk)=entier
      else
        print*,' *##  attention dans LEN parametre de mauvais type'
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2125  continue
c     index
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
        debstr(ptstk-1)=0
        finstr(ptstk-1)=-1
      endif
      if(   (typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)
     + .or.(typstk(ptstk-1).ne.chaine.and.typstk(ptstk-1).ne.fchaine)
     + )then
        print*,' *##  attention dans INDEX parametre de mauvais type'
        ptstk=ptstk-nbpara+1
        stack(ptstk)=0
        typstk(ptstk)=entier
        goto 21999
      endif
      if(debstr(ptstk).le.finstr(ptstk))then
        deb2=debstr(ptstk)
        fin2=finstr(ptstk)
      else
        deb2=1
        fin2=mem(stack(ptstk))
      endif
      if(debstr(ptstk-1).le.finstr(ptstk-1))then
        deb1=debstr(ptstk-1)
        fin1=finstr(ptstk-1)
      else
        deb1=1
        fin1=mem(stack(ptstk-1))
      endif
      l1=fin1-deb1+1
      l2=fin2-deb2+1
      if(debug)then
        print*,'     l1=',l1,' deb1=',deb1,' fin1=',fin1
        print*,'     l2=',l2,' deb2=',deb2,' fin2=',fin2
      endif
c     index de la sous chaine 2 dans la chaine 1
      l=0
      if(l1.ge.l2)then
       do i=1,l1-l2
         do k=1,l2
           if(debug)then
             print*,i,k,' ch1="',char(mem(stack(ptstk-1)+i+k-1)),'"'
             print*,i,k,' ch2="',char(mem(stack(ptstk)+k)),'"'
           endif
           if(mem(stack(ptstk-1)+i+k-1).ne.mem(stack(ptstk)+k))then
             goto 21888
           endif
         enddo
         l=i
         goto 21887
21888    continue
       enddo
21887  continue
      endif
      ptstk=ptstk-nbpara+1
      stack(ptstk)=l
      typstk(ptstk)=entier
      if(debug)print*,'   return l=',l,' ptstk=',ptstk
      goto 21999

c
21999 continue
      pt=pt+1
      goto 10000
c
c
22    continue
c     [impression]
      if(debug)then
        print*,' *## write 1 variable sur',ioetiq
        print*,' *##        type=',typstk(ptstk)
     +                 ,' stack=',stack(ptstk)
        print*,' *##         indx=',indx
      endif
      if(indx.gt.131-27)then
         if(ioetiq.eq.5)ioetiq=6
         write(ioetiq,*)(iobuf(i:i),i=1,indx-1)
         indx=1
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      endif
      ityp=typstk(ptstk)
      if(ityp.eq.reel.or.ityp.eq.freel)then
        if(debug)print*,'  ## reel:',rstack(ptstk)
        indx=indx+1
        write(iobuf(indx:),'(g14.7)')rstack(ptstk)
        l=14
        call zgpack(iobuf(indx:indx+l-1),l)
        indx=indx+l
      elseif(ityp.eq.double.or.ityp.eq.fdouble)then
        if(debug)print*,'  ## double:',dstack(ptstk)
        indx=indx+1
        write(iobuf(indx:),'(g27.17)')dstack(ptstk)
        l=27
        call zgpack(iobuf(indx:indx+l-1),l)
        indx=indx+l
      elseif(ityp.eq.bool.or.ityp.eq.fbool)then
        indx=indx+1
        if(stack(ptstk).ne.non)then
          if(debug)print*,'  ## bool: TRUE'
          iobuf(indx:indx)='T'
          indx=indx+1
        else
          if(debug)print*,'  ## bool: FALSE'
          iobuf(indx:indx)='F'
          indx=indx+1
        endif
      elseif(ityp.eq.entier.or.ityp.eq.fentier)then
        if(debug)print*,'  ## entier:',stack(ptstk)
        indx=indx+1
        write(iobuf(indx:),'(i9)')stack(ptstk)
        l=9
        call zgpack(iobuf(indx:indx+l-1),l)
        indx=indx+l
      elseif(ityp.eq.chaine.or.ityp.eq.fchaine)then
        if(debug)then
          print*,'  ##    write string= "'
     +     ,(char(mem(stack(ptstk)+j)),j=1,mem(stack(ptstk))),'"'
          print*,'  debstr=',debstr(ptstk)
          print*,'  finstr=',finstr(ptstk)
        endif
c        fabrication du format
        if(finstr(ptstk).ge.debstr(ptstk))then
          long=finstr(ptstk)-debstr(ptstk)+1
          long=min(long,132-indx-1)
          write(forma,'(a1,i4,a3)') '(',long,'a1)'
          write(iobuf(indx:),forma,iostat=iost)
     &     (char(mem(stack(ptstk)+j)),j=debstr(ptstk),finstr(ptstk))
        else
          long=mem(stack(ptstk))
          long=min(long,132-indx-1)
          write(forma,'(a1,i4,a3)') '(',long,'a1)'
          write(iobuf(indx:),forma,iostat=iost)
     &     (char(mem(stack(ptstk)+j)),j=1,long)
        endif
        if(iost.ne.0)then
           print*,'   erreur dans utilisation du format fabrique'
           print*,'   le format est:',forma,' longueur=',long
        endif
        indx=indx+long
        debstr(ptstk)=0
        finstr(ptstk)=-1
      elseif(ityp.eq.adress)then
        if(debug)print*,' *## adresse:',stack(ptstk)
        indx=indx+1
        write(iobuf(indx:),'(i9)')stack(ptstk)
        l=9
        call zgpack(iobuf(indx:indx+l-1),l)
        indx=indx+l
      else
        print*,'################ bug:dans print, type inconnu:',ityp
      endif
      if(debug)print*,'  ##  nombre de caracteres total genere=',indx-1
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
c
c
23    continue
c     [pushad]
      if(debug)then
        print*,' *## push_adr ',indir,gener(pt+1),' type=',typ
      endif
      pt=pt+1
      ptstk=ptstk+1
      if(ptstk.gt.mxstk)then
        print*,'PUSHAD:OVERFLOW DE STACK ',ptstk
        print*,'A L''INSTRUCTION NUMERO: ',pt-1
        return
      endif
      if(indir.eq.'*')then
c        indirection
         stack(ptstk)=mem(gener(pt))
      else
c       adressage normal
        stack(ptstk)=gener(pt)
      endif
      if(debug)then
        print*,'         stack=',stack(ptstk)
        print*,'          debstr=',debstr(ptstk)
        print*,'          finstr=',finstr(ptstk)
      endif
      typstk(ptstk)=typ
      if(typ.eq.chaine.or.typ.eq.fchaine)then
        if(debstr(ptstk).gt.finstr(ptstk))then
          debstr(ptstk)=1
          finstr(ptstk)=mem(stack(ptstk))
        endif
        if(debug)then
          print*,'      resolu  debstr=',debstr(ptstk)
          print*,'      resolu  finstr=',finstr(ptstk)
        endif
      endif
      pt=pt+1
      goto 10000
c
c
24    continue
      if(debug)print*,' *## ne',typstk(ptstk)
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
        debstr(ptstk-1)=0
        finstr(ptstk-1)=-1
      endif
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk-1).ne.stack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk-1).ne.rstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk-1).ne.dstack(ptstk))then
          stack(ptstk-1)=oui
        else
          stack(ptstk-1)=non
        endif
      elseif(typstk(ptstk).eq.chaine)then
        if(debug)then
          print*,'      debstr=',debstr(ptstk)
          print*,'      finstr=',finstr(ptstk)
          print*,'      debstr(-1)=',debstr(ptstk-1)
          print*,'      finstr(-1)=',finstr(ptstk-1)
        endif
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        if(debstr(ptstk-1).le.finstr(ptstk-1))then
          deb2=debstr(ptstk-1)
          fin2=finstr(ptstk-1)
        else
          deb2=1
          fin2=mem(stack(ptstk-1))
        endif
        result=non
        j=deb2
        do i=deb1,fin1
          if(j.le.fin2)then
            if(mem(stack(ptstk)+i).ne.mem(stack(ptstk-1)+j))then
              result=oui
              goto 2400
            endif
          endif
          j=j+1
        enddo
        do i=j,fin2
          if(mem(stack(ptstk)+i).ne.ichar(' '))then
            result=oui
            goto 2400
          endif
        enddo
2400    continue
        stack(ptstk-1)=result
      endif
      if(debug)print*,'  "NE"  renvoie:',stack(ptstk-1)
      ptstk=ptstk-1
      typstk(ptstk)=bool
      pt=pt+1
      goto 10000
c
c
25    continue
      if(debug)
     +print*,' *## offset, calcul deplacement pour nombre d''indices='
     +       ,gener(pt+1),gener(pt+2)
      pt=pt+1
      nbindi=gener(pt)
      pt=pt+2
      if(debug)print*,'   adresse tableau=',gener(pt-1)
c     les extremas sont dans la pile stack, il y en a 2*nbindi (min:max)
c     les valeurs des indices sont en dessous dans la pile stack, il y en a
c                nbindi
      idep=1
      ic=1
      do i=1,nbindi
c       teste si indice dans les limites
        if(typstk(ptstk-3*nbindi+i).eq.entier
     +  .or.typstk(ptstk-3*nbindi+i).eq.fentier)then
          indic=stack(ptstk-3*nbindi+i)
        elseif(typstk(ptstk-3*nbindi+i).eq.reel
     +  .or.typstk(ptstk-3*nbindi+i).eq.freel)then
          indic=rstack(ptstk-3*nbindi+i)
        elseif(typstk(ptstk-3*nbindi+i).eq.double
     +  .or.typstk(ptstk-3*nbindi+i).eq.fdouble)then
          indic=dstack(ptstk-3*nbindi+i)
        else
          print*,'ERREUR TYPE DE L''INDICE INCONNU'
     +          ,typstk(ptstk-3*nbindi+i)
        endif
        if(indic.lt.stack(ptstk+2*(i-nbindi)-1).or.
     &     indic.gt.stack(ptstk+2*(i-nbindi)))then
           print*,'###debordement de l''indice ',i,
     &     ' qui vaut: ',indic
           print*,' *## pt= ',pt,' nbindi=',nbindi
           print*,' *## ptstk=',ptstk
           print*,' *## mini=',stack(ptstk+2*(i-nbindi)-1)
     +           ,' type=',typstk(ptstk+2*(i-nbindi)-1)
           print*,' *## maxi=',stack(ptstk+2*(i-nbindi))
     +           ,' type=',typstk(ptstk+2*(i-nbindi))
           print*,' *## stack= ',(',',l,'=',stack(l) ,l=ptstk,1,-1)
           print*,' *## rstack=',(',',l,'=',rstack(l),l=ptstk,1,-1)
           print*,' *## typstk=',(',',l,'=',typstk(l),l=ptstk,1,-1)
           print*,' *## mem=',(mem(l),l=1,10)
c           print*,' *## mem=',(mem(l),l=11,20)
c           print*,' *## rmem=',(rmem(l),l=1,10)
c           print*,' *## rmem=',(rmem(l),l=11,20)
           return
        endif
        if(i.gt.1)ic=ic*(stack(ptstk+2*(i-nbindi-1))
     &                   -stack(ptstk+2*(i-nbindi-1)-1)  +1)
        if(typ.eq.chaine)then
          idep=idep+ic*(indic-stack(ptstk+2*(i-nbindi)-1))
     +                *mem(gener(pt-1))
        else
          idep=idep+ic*(indic-stack(ptstk+2*(i-nbindi)-1))
        endif
      enddo
c     on decremente la pile
      ptstk=ptstk-3*nbindi
c     on met en sommet de pile le deplacement
      ptstk=ptstk+1
      if(ptstk.gt.mxstk)then
         print*,' OFFSET:ERREUR: OVERFLOW DE STACK ',ptstk
         print*,' A L''INSTRUCTION NUMERO: ',pt
         return
      endif
      if(typ.ne.chaine.and.typ.ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      endif
      if(typ.eq.double)then
        idep= 2*idep
      elseif(typ.eq.chaine)then
        debstr(ptstk)=1
        finstr(ptstk)=mem(gener(pt-1))
      endif
      stack(ptstk)=idep
      typstk(ptstk)=entier
      if(debug)then
        print*,' *##       deplacement mis en pile: ',idep
     +          ,' en  ptstk=',ptstk
        print*,'     debstr=',debstr(ptstk)
        print*,'     finstr=',finstr(ptstk)
      endif
      goto 10000
c
c
26    continue
      print*,pt,'ERREUR INTERP CODOP 26 INEXISTANT'
      stop
      goto 10000
c
c
27    continue
      print*,'STOP.   PTSTK=',ptstk,' PT=',pt
      return
c
c
28    continue
      if(debug)print*,' *## call sur adresse ',gener(pt+1),
     +' nombre de parametres effectifs:',stack(ptstk)
      pt=pt+1
      iretur=pt+1
      pt=gener(pt)+1
      if(pt-1.gt.0)then
        if(debug)print*,' pt-1=',pt-1
        if(debug)print*,'gener(pt)=',gener(pt-1)
        mem(gener(pt-1))=iretur
      else
        print*,'ZGRUN: erreur call sur subroutine non definie',pt
        return
      endif
      if(debug)print*,' *## on va en:',pt,' on y trouve l''instruction:'
     +      ,gener(pt)
      goto 10000
c
c
29    continue
      print*,pt,'ERREUR INTERP CODOP 29 INEXISTANT'
      stop
      goto 10000
c
c
30    continue
      if(debug)
     + print*,' *## debpro, nombre de parametres en stack:',stack(ptstk)
      pt=pt+1
      if(debug)
     + print*,'             nombre de parametres attendus:',gener(pt)
        if(stack(ptstk).ne.gener(pt))then
          print*,'ERREUR DEBPRO  nombre de parametres en stack:'
     +      ,stack(ptstk)
          print*,'             nombre de parametres attendus:'
     +           ,gener(pt)
          stack(ptstk)=gener(pt)
      endif
      n=stack(ptstk)
      do i=1,n
        pt=pt+1
        if(debug)
     +     print*,' *##   adresse parametre',i,'  =',gener(pt)
     +     ,'  valeur',stack(ptstk-n+i-1),' type=',zgtype(gener(pt))
        mem(gener(pt))=stack(ptstk-n+i-1)
      enddo
      pt=pt+1
      if(debug)then
        do i=1,ptstk
          print*,' *##',i,'  stack=',stack(i),rstack(i),dstack(i)
     +        ,'  type=',typstk(i)
        enddo
      endif
      ptstk=ptstk-n-1
      goto 10000
c
c
31    continue
c     [ranger]
      if(debug)print*,' *## ranger en',gener(pt+1)
c     range le sommet de pile a l'adresse dans gener(pt+1) et decremente la pile
      pt=pt+1
      if(indir.eq.'*')then
c       indirection
        if(typ.eq.entier.or.typ.eq.fentier)then
          mem(mem(gener(pt)))=stack(ptstk)
        elseif(typ.eq.reel.or.typ.eq.freel)then
          rmem(mem(gener(pt)))=rstack(ptstk)
        elseif(typ.eq.double.or.typ.eq.fdouble)then
          dmem(mem(gener(pt))/2+1)=dstack(ptstk)
        else
          print*,'ERREUR *RANGER TYP INCONNU',typ
        endif
      else
c       adressage normal
        if(typ.eq.entier.or.typ.eq.fentier)then
          mem(gener(pt))=stack(ptstk)
        elseif(typ.eq.reel.or.typ.eq.freel)then
          rmem(gener(pt))=rstack(ptstk)
        elseif(typ.eq.double.or.typ.eq.fdouble)then
          dmem(gener(pt)/2+1)=dstack(ptstk)
        else
          print*,'ERREUR RANGER TYP INCONNU',typ
        endif
      endif
      pt=pt+1
      ptstk=ptstk-1
      goto 10000
c
c
32    continue
c      wait n
c        n < 0 pas de wait
c        n=0 wait sur la console
c        n > 0 wait en secondes
      if(typ.eq.entier.or.typ.eq.fentier)then
        second=stack(ptstk)
      elseif(typ.eq.reel.or.typ.eq.freel)then
        second=rstack(ptstk)
      elseif(typ.eq.double.or.typ.eq.fdouble)then
        second=dstack(ptstk)
      else
        print*,'ERREUR WAIT TYP INCONNU',typ
      endif
      ptstk=ptstk-1
      if(second.gt.0)then
c       conversion secondes en unitees internes
        print*,' *## wait:on attent ',second,' secondes'
cd        call cal_$sec_to_clock(second,clock)
cd        call time_$wait(int2(0),clock,ist)
      elseif(second.eq.0)then
cx        print*,' *## wait sur la console, tapez (rc)'
cx        print*,' *##',(char(7),i=1,20),'?'
        read(*,'(a77)',err=10000)iobuf
      endif
      pt=pt+1
      goto 10000
c
c
33    continue
      print*,pt,'ERREUR INTERP CODOP 33 INEXISTANT'
      stop
      goto 10000
c
c
34    continue
      print*,pt,'ERREUR INTERP CODOP 34 INEXISTANT'
      stop
      return
c
c
35    continue
      print*,pt,'ERREUR INTERP CODOP 35 INEXISTANT'
      stop
      goto 10000
c
c
36    continue
c     [pushta]
      if(debug)then
        print*,' *## push_id_tableau ',gener(pt+1),' type=',typ
        print*,'    stack()=',stack(ptstk)
      endif
      pt=pt+1
c     on ne fait pas l'incrementation de ptstk, car elle a ete faite
c     par offset qui est toujours effectue avant pushid
      if(indir.eq.'*')then
c       indirection
        if(typ.eq.entier.or.typ.eq.fentier)then
c          print*,'*ipushta gener=',gener(pt),' stack=',stack(ptstk)
c     +          ,' mem=',mem(gener(pt))
c     +          ,' index=',    mem(gener(pt)) + stack(ptstk)-1
          stack(ptstk)=mem( mem(gener(pt)) + stack(ptstk)-1 )
        elseif(typ.eq.reel.or.typ.eq.freel)then
          rstack(ptstk)=rmem( mem(gener(pt)) + stack(ptstk)-1 )
        elseif(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'*dpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +          ,' mem=',mem(gener(pt))
c     +          ,' index=',    (mem(gener(pt)) + stack(ptstk)-2)/2+1
          dstack(ptstk)=dmem( (mem(gener(pt)) + stack(ptstk)-2)/2+1 )
        elseif(typ.eq.chaine.or.typ.eq.fchaine)then
c          print*,'*cpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +          ,' mem=',mem(gener(pt))
c     +          ,' index=',    mem(gener(pt)) + stack(ptstk)-1
          stack(ptstk)= mem(gener(pt)) + stack(ptstk)-1
          if(debstr(ptstk+1).gt.finstr(ptstk+1))then
            debstr(ptstk)=1
            finstr(ptstk)=mem(gener(pt))
          else
            debstr(ptstk)=debstr(ptstk+1)
            finstr(ptstk)=finstr(ptstk+1)
          endif
          if(debug)then
            print*,'      resolu  debstr=',debstr(ptstk)
            print*,'      resolu  finstr=',finstr(ptstk)
          endif
        else
          print*,'ERREUR *PUSHTA TYP INCONNU',typ
        endif
      else
c       adressage normal
        if(typ.eq.entier.or.typ.eq.fentier)then
c          print*,'ipushta gener=',gener(pt),' stack=',stack(ptstk)
c     +            ,' index=', gener(pt) + stack(ptstk)-1
          stack(ptstk)=mem( gener(pt) + stack(ptstk)-1 ) 
        elseif(typ.eq.reel.or.typ.eq.freel)then
c          print*,'pt=',pt
c          print*,'rpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +            ,' index=',gener(pt)+stack(ptstk)-1
          rstack(ptstk)=rmem(gener(pt)+stack(ptstk)-1)
        elseif(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'dpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +            ,' index=',(gener(pt) + stack(ptstk)-2)/2+1
          dstack(ptstk)=dmem( (gener(pt) + stack(ptstk)-2)/2+1 )
c          print*,'   dval=',dstack(ptstk)
        elseif(typ.eq.chaine.or.typ.eq.fchaine)then
c          print*,'cpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +            ,' index=', gener(pt) + stack(ptstk)-1
          stack(ptstk)=gener(pt)+stack(ptstk)-1
          if(debstr(ptstk+1).gt.finstr(ptstk+1))then
            debstr(ptstk)=1
            finstr(ptstk)=mem(gener(pt))
          else
            debstr(ptstk)=debstr(ptstk+1)
            finstr(ptstk)=finstr(ptstk+1)
          endif
          if(debug)then
            print*,'      resolu  debstr=',debstr(ptstk)
            print*,'      resolu  finstr=',finstr(ptstk)
          endif
        else
          print*,'ERREUR PUSHTA TYP INCONNU',typ
        endif
      endif
      if(debug)print*,'    adresse=stack()=',stack(ptstk)
      typstk(ptstk)=typ
      pt=pt+1
      goto 10000
c
c
37    continue
c     [pushat]
      if(debug)print*,' *## push_adr_tableau ',gener(pt+1),' type=',typ
      pt=pt+1
c     on ne fait pas l'incrementation de ptstk, car elle a ete faite
c     par offset qui est toujours effectue avant pushad
      if(indir.eq.'*')then
c       indirection
        if(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'*dpush_ad_tab stack=',stack(ptstk),' gener=',gener(pt)
c     + ,' mem=',mem(gener(pt)),' index=',mem(gener(pt)) + stack(ptstk)
          stack(ptstk)=mem(gener(pt)) + stack(ptstk)-2
        else
          stack(ptstk)=mem(gener(pt)) + stack(ptstk)-1
        endif
      else
c       adressage normal
        if(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'dpush_ad_tab stack=',stack(ptstk),' gener=',gener(pt)
c     +            ,' index=',gener(pt) + stack(ptstk)-2
          stack(ptstk)=gener(pt) + stack(ptstk)-2
        else
          stack(ptstk)=gener(pt) + stack(ptstk)-1
        endif
      endif
      if(typ.eq.chaine.or.typ.eq.fchaine)then
        if(debstr(ptstk).gt.finstr(ptstk))then
          debstr(ptstk)=1
          finstr(ptstk)=mem(gener(pt))
        endif
      endif
      if(debug)then
        print*,'      resolu  debstr=',debstr(ptstk)
        print*,'      resolu  finstr=',finstr(ptstk)
      endif
      typstk(ptstk)=adress
      pt=pt+1
      goto 10000
c
c
38    continue
      if(debug)then
        print*,' *## CALL FORTRAN EN TESTE',ptstk
        print*,' *## nb param=',stack(ptstk)
      endif
      pt=pt+1
      if(debug)then
        do i=1,stack(ptstk)
          print*,i,' type=',typstk(ptstk-i)
        enddo
      endif
      call zgfort(mem,rmem,dmem,sizmem,typstk(ptstk-stack(ptstk))
     +     ,stack(ptstk-stack(ptstk)),stack(ptstk))
      ptstk=ptstk-stack(ptstk)-1
      goto 10000

39    continue
      if(debug)print*,' *## FOR   goto',gener(pt+1)
       pt=pt+1
       j=0
       if(typstk(ptstk-2).eq.entier.or.typstk(ptstk-2).eq.fentier)then
         if(debug)print*,' iindex=',stack(ptstk-2)
     +                  ,' iuntil=',stack(ptstk-1)
     +                  ,' istep=',stack(ptstk)
         if(  stack(ptstk).gt.0.
     +   .and.stack(ptstk-2).gt.stack(ptstk-1))then
           j=1
         endif
         if(  stack(ptstk).lt.0.
     +   .and.stack(ptstk-2).lt.stack(ptstk-1))then
           j=1
         endif
       elseif(typstk(ptstk-2).eq.reel.or.typstk(ptstk-2).eq.freel)then
         if(debug)print*,' rindex=',rstack(ptstk-2)
     +                  ,' runtil=',rstack(ptstk-1)
     +                  ,' rstep=',rstack(ptstk)
         if(  rstack(ptstk).gt.0.
     +   .and.rstack(ptstk-2).gt.rstack(ptstk-1))then
           j=1
         endif
         if(  rstack(ptstk).lt.0.
     +   .and.rstack(ptstk-2).lt.rstack(ptstk-1))then
           j=1
         endif
       elseif(typstk(ptstk-2).eq.double.or.typstk(ptstk-2).eq.fdouble)
     + then
         if(debug)print*,' dindex=',dstack(ptstk-2)
     +                  ,' duntil=',dstack(ptstk-1)
     +                  ,' dstep=',dstack(ptstk)
         if(  dstack(ptstk).gt.0.
     +   .and.dstack(ptstk-2).gt.dstack(ptstk-1))then
           j=1
         endif
         if(  dstack(ptstk).lt.0.
     +   .and.dstack(ptstk-2).lt.dstack(ptstk-1))then
           j=1
         endif
       else
          print*,'ERREUR  FOR TYP INCONNU',typstk(ptstk-2)
       endif
       if(j.eq.1)then
         ptstk=ptstk-3
         pt=gener(pt)
         goto 10000
       else
         ptstk=ptstk-3
         pt=pt+1
         goto 10000
       endif

40    continue
      if(debug)print*,' *## GOTO INDEXE ',gener(pt+1),stack(ptstk)
       pt=pt+1
       l=gener(pt)
       if(stack(ptstk).ge.1.and.stack(ptstk).le.gener(pt))then
         if(indir.eq.'*')then
           pt=mem(stack(ptstk-l-1+stack(ptstk)))
         else
           pt=stack(ptstk-l-1+stack(ptstk))
         endif
       else
         pt=pt+1
       endif
       ptstk=ptstk-l-1
       goto 10000

41    continue
      if(debug)print*,' *## FLUSH',indx,' sur',ioetiq
        if(indx.gt.1)then
          if(ioetiq.eq.5)ioetiq=6
          write(ioetiq,*)(iobuf(i:i),i=1,indx-1)
        endif
        indx=1
        pt=pt+1
       goto 10000

42    continue
      if(debug)print*,' *## IOETIQ',stack(ptstk)
       ioetiq=stack(ptstk)
       indx=1
       etiq_err=-1
       etiq_end=-1
       ptstk=ptstk-1
       pt=pt+1
      goto 10000
      
43    continue
      if(debug)then
        print*,' *## OPEN',stack(ptstk),stack(ptstk-1)
        print*,'      debstr=',debstr(ptstk)
        print*,'      finstr=',finstr(ptstk)
        print*,'      debstr(-1)=',debstr(ptstk-1)
        print*,'      finstr(-1)=',finstr(ptstk-1)
        print*,'      typstk=',typstk(ptstk)
        print*,'      typstk(-1)=',typstk(ptstk-1)
      endif
      pt=pt+1
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
        debstr(ptstk-1)=0
        finstr(ptstk-1)=-1
      endif
      if(typstk(ptstk).eq.chaine)then
c       c'est le nom du fichier
c        l=mem(stack(ptstk))
        k=0
        do j=debstr(ptstk),finstr(ptstk)
          k=k+1
          namfil(k:k)=char(mem(stack(ptstk)+j))
        enddo
      else
c      c'est l'etiquette logique
       ioetiq=stack(ptstk)
      endif
      if(typstk(ptstk-1).eq.chaine)then
c       c'est le nom du fichier
c        l=mem(stack(ptstk)-1)
        k=0
        do j=debstr(ptstk-1),finstr(ptstk-1)
          k=k+1
          namfil(k:k)=char(mem(stack(ptstk-1)+j))
        enddo
      else
c      c'est l'etiquette logique
       ioetiq=stack(ptstk-1)
      endif
      if(debug)print*,' *## OPEN  unit=',ioetiq
     +             ,' file="',namfil(1:k),'"'
      open(unit=ioetiq,file=namfil(1:k))
      ptstk=ptstk-2
      goto 10000

44    continue
      if(debug)print*,' *## CLOSE',stack(ptstk)
       close(stack(ptstk))
       ptstk=ptstk-1
       pt=pt+1
      goto 10000

45    continue
      if(debug)then
        print*,' *## READ 1 variable sur',ioetiq
        print*,' *##        typ=',typ
        print*,' *##        typstk=',typstk(ptstk)
     +                 ,' stack=',stack(ptstk)
        print*,'*##         indx=',indx
        print*,'  iobuf="',iobuf,'"'
        print*,'etiq_err=',etiq_err
        print*,'etiq_end=',etiq_end
      endif
      ityp=typ
      if(typ.ne.chaine.and.typ.ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      endif
      if(ityp.eq.chaine.or.ityp.eq.fchaine)then
        do j=debstr(ptstk),finstr(ptstk)
          mem(stack(ptstk)+j)=ichar(' ')
        enddo
      endif
      signee=1.d00
4500  continue
      if(indx.gt.131)then
        if(ioetiq.eq.6)ioetiq=5
        read(ioetiq,'(a)',end=9997,err=9998)iobuf
        if(debug)print*,'iobuf="',iobuf,'"'
        indx=1
      endif
      if(iobuf(indx:indx).eq.' ')then
        indx=indx+1
        goto 4500
      endif
      if(iobuf(indx:indx).eq.'-')then
        signee=-signee
        indx=indx+1
        goto 4500
      elseif(iobuf(indx:indx).eq.'+')then
        indx=indx+1
        goto 4500
      endif
      ptbuf=indx
      sizden=0
      if(ityp.ne.chaine.and.ityp.ne.fchaine)then
        if(.not.zgnumm(iobuf))then
c         c'est une chaine ou un booleen
        endif
        rval=rval*signee
      endif
      indx=ptbuf
      if(ityp.eq.reel.or.ityp.eq.freel)then
        if(debug)print*,'  ## reel:',rval
        rmem(stack(ptstk))=rval
      elseif(ityp.eq.double.or.ityp.eq.fdouble)then
        if(debug)print*,'  ## double:',rval
        dmem(stack(ptstk))=rval
      elseif(ityp.eq.bool.or.ityp.eq.fbool)then
        mem(stack(ptstk))=rval
      elseif(ityp.eq.entier.or.ityp.eq.fentier)then
        if(debug)print*,'  ## entier:',rval
        mem(stack(ptstk))=rval
      elseif(ityp.eq.chaine.or.ityp.eq.fchaine)then
        if(debug)then
          print*,'        debstr=',debstr(ptstk)
          print*,'        finstr=',finstr(ptstk)
        endif 
        do j=debstr(ptstk),finstr(ptstk)
          if(indx.le.131)then
            mem(stack(ptstk)+j)=ichar(iobuf(indx:indx))
          else
            mem(stack(ptstk)+j)=ichar(' ')
          endif
          if(debug)then
            print*,j,'  get="',char(mem(stack(ptstk)+j)),'"'
          endif 
          indx=indx+1
        enddo
      elseif(ityp.eq.adress)then
        if(debug)print*,'  ## adresse:',rval
        mem(stack(ptstk))=rval
      else
        print*,'################ bug:dans read, type inconnu:',ityp
      endif
      indx=indx+1
      ptstk=ptstk-1
      pt=pt+1
      goto 10000
                
46    continue
      if(debug)print*,' *## READ_BUF',indx,' sur',ioetiq
        if(ioetiq.eq.6)ioetiq=5
        read(ioetiq,'(a)',end=9995,err=9996)iobuf
        if(debug)then
           print*,'iobuf="',iobuf,'"'
           print*,'etiq_err=',etiq_err
           print*,'etiq_end=',etiq_end
        endif
        indx=1
        pt=pt+1
       goto 10000                      
            
47    continue   !  conc2
      if(debug)then
        print*,'     ',stack(ptstk-1),' //',stack(ptstk)
        print*,'      gauche=',stack(ptstk-1)
        print*,'      droite=',stack(ptstk)
        print*,'      debstr=',debstr(ptstk)
        print*,'      finstr=',finstr(ptstk)
        print*,'      debstr(-1)=',debstr(ptstk-1)
        print*,'      finstr(-1)=',finstr(ptstk-1)
        print*,'  ## gauche="'
     +     ,(char(mem(stack(ptstk-1)+i)),i=1,mem(stack(ptstk-1))),'"'
        print*,'  ## droite="'
     +     ,(char(mem(stack(ptstk)+i)),i=1,mem(stack(ptstk))),'"'
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        print*,'CONC2:erreur en ptstk: mauvais type',typstk(ptstk)
      endif
      if(typstk(ptstk-1).ne.chaine.and.typstk(ptstk-1).ne.fchaine)then
        print*,'CONC2:erreur en ptstk-1: mauvais type',typstk(ptstk-1)
      endif
c     allocation de la chaine resultat      
      if(debstr(ptstk).le.finstr(ptstk))then
        deb1=debstr(ptstk)
        fin1=finstr(ptstk)
      else
        deb1=1
        if(indir.eq.'*')then
          fin1=mem(mem(stack(ptstk)))
        else
          fin1=mem(stack(ptstk))
        endif
      endif
      if(debstr(ptstk-1).le.finstr(ptstk-1))then
        deb2=debstr(ptstk-1)
        fin2=finstr(ptstk-1)
      else
        deb2=1
        if(indir.eq.'*')then
          fin2=mem(mem(stack(ptstk-1)))
        else
          fin2=mem(stack(ptstk-1))
        endif
      endif
     
      l=fin2-deb2+1+fin1-deb1+1
      ia=0
      call aldyalc(mem(debdyn),l+1,ia,'zgrun ia')    ! un de plus pour le nombre de caracteres
      if(ia.le.0)then
        print*,'ERREUR CONC2 plus de place dans zone dynamique'
c       liste du super tableau
        call aldyimc(mem(debdyn))
        pt=pt+1
        goto 10000
      endif
      ia=ia+debdyn-1   ! translation d'adresse
c     recopie
      mem(ia)=l  ! nombre de caracteres
      j=0
      do i=deb2,fin2
        j=j+1
        mem(ia+j)=mem(stack(ptstk-1)+i)
      enddo
      do i=deb1,fin1
        j=j+1
        mem(ia+j)=mem(stack(ptstk)+i)
      enddo
c     liberation si necessaire ( si les chaines etaient en zone dynamique)
      if(stack(ptstk).gt.debdyn)then
        j=stack(ptstk)-debdyn+1
        call aldydl(mem(debdyn),j)
      endif
      ptstk=ptstk-1
      if(stack(ptstk).gt.debdyn)then
        j=stack(ptstk)-debdyn+1
        call aldydl(mem(debdyn),j)
      endif
c     on met la chaine dynamique en pile
      stack(ptstk)=ia
      debstr(ptstk)=1
      finstr(ptstk)=l  ! longueur de la chaine cree
      pt=pt+1
      goto 10000

48    continue    ! substr
      if(debug)then
        print*,'          ',stack(ptstk-1),':',stack(ptstk)
      endif
      if(indir.eq.'*')then
        debstr(ptstk-1)=mem(stack(ptstk-1))
        finstr(ptstk-1)=mem(stack(ptstk))
      else
        debstr(ptstk-1)=stack(ptstk-1)
        finstr(ptstk-1)=stack(ptstk)
      endif
      debstr(ptstk)=0
      finstr(ptstk)=-1
      ptstk=ptstk-2
      pt=pt+1
      goto 10000

49    continue ! ioerr
      if(debug)print*,' *## IOERR',gener(pt+1)
      if(indir.eq.'*')then
        etiq_err=mem(gener(pt+1))
      else
        etiq_err=gener(pt+1)
      endif
      indx=1
      pt=pt+2
      goto 10000

50    continue ! ioend
      if(debug)print*,' *## IOEND',gener(pt+1)
      if(indir.eq.'*')then
        etiq_end=mem(gener(pt+1))
      else
        etiq_end=gener(pt+1)
      endif
      indx=1
      pt=pt+2
      goto 10000
c

       
9997   continue
        ptstk=ptstk-1
9995   continue
        print*,' end_of_file en lecture de',ioetiq
        iobuf=' '
        indx=1
        if(etiq_end.gt.0)then
          pt=etiq_end
        else
          pt=pt+1
        endif
        goto 10000

9998   continue
        ptstk=ptstk-1
9996   continue
        print*,' erreur en lecture de',ioetiq
        iobuf=' '
        indx=1
        if(etiq_err.gt.0)then
          pt=etiq_end
        else
          pt=pt+1
        endif
        goto 10000
      end

