      subroutine ygrun(gener,sizgen,mem,rmem,dmem,sizmem,start)
      integer sizgen,sizmem,start
      integer gener(sizgen),mem(sizmem)
      real    rmem(sizmem)   
      double precision dmem(sizmem/2)
      include 'bds.ins'
      include 'td2d.ins'
      include 'genere.ins'
c================================================================
c          pour le wait
      integer second
c      integer*2 clock(3)
      integer sizio
      parameter(sizio=1023)
      character iobuf*1023
      character forma*16
c================================================================
      external ygcode,ygtype,motcle,lire_obj,stereo,valmotcle
      external xgnumm,longg,get_obj,find_obj,iinfo,zfndtc,decod
      external rinfo,dinfo
      real rinfo
      double precision dinfo
      character*12 ygcode
      character*12 ygtype
      character*32 motcle
      integer valmotcle,get_obj,find_obj
      integer lire_obj,stereo,longg,iinfo,zfndtc
      logical xgnumm
      double precision decod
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
      integer i,j,jj,k,l,pt,codop,typ,indic,debdyn,ia,ires
c     contexte general
      integer contexte
      integer deb1,fin1,deb2,fin2,l1,l2,result
c     index d'impression
      integer indx,lect
c     etiq logique d'impression
      integer ioetiq
      character*256 namfil
      double precision signee
      integer etiq_err,etiq_end
      character*1 indir
      character*256 buf
      integer lbuf,nbcar
      integer adr1
c      real  maxp(2),minp(2),stepp(2)
c      integer dimf,choixf,typf
c    
6543  continue
      print*,' ....... INTERPRETATION DU CODE GENERE .......'
      i=1
      if(debug)then
        print*,'  ## Debut=',gener(1),' taille genere=',gener(2)
     +               ,'<=',sizgen,' start=',start
        print*,'  ## Memoire totale=',sizmem
     +      ,'  ## Memoire statique=',mem(1),'<=',sizmem
      endif
      if(mem(1).gt.sizmem)then
        print*,' ABANDON DU RUN CAR PAS ASSEZ DE MEMOIRE'               #FR
c       print*,' WE LEAVE THE RUN BECAUSE NOR ENOUGH MEMORY'            #GB
     +         ,mem(1),' > ',sizmem
        return
      endif
      debdyn=mem(1)+1
      if(debug)print*,'  ## Memoire dynamique=',sizmem-debdyn
      if(sizmem-debdyn.lt.1000)then
        print*,' ABANDON DU RUN CAR PAS ASSEZ DE MEMOIRE DYNAMIQUE'     #FR
c       print*,' WE LEAVE THE RUN BECAUSE NOR ENOUGH DYNAMIQUE MEMORY ' #GB
     +         ,sizmem-debdyn,' < 1000'
        return
      endif
      if(debug)then
        print*,'  ## Debut de la memoire dynamique',debdyn              #FR
        print*,'  ## On met un allocateur dans la memoire dynamique'    #FR
c       print*,'  ## Begining of allocated memory',debdyn               #GB
c       print*,'  ## We install a allocator in dynamique memory'        #GB
      endif
      call aldyin(mem(debdyn),sizmem-debdyn-1)
c      call aldyimc(mem(debdyn))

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
      contexte=no_interprete
      chxcom=vide


10000 continue
      if(pt.gt.gener(2))then
        print*,' FIN EXECUTION CAR FIN DU BUFFER DE GENERATION'         #FR
c       print*,' END EXECUTION BECAUSE END OF GENERATION BUFFER'        #GB
        print*,' PTSTK=',ptstk,' PT=',pt
        start=pt
        return
      elseif(pt.lt.1)then
        print*,' RETURN  pt=',pt
        return
      elseif(ptstk.lt.0)then
         print*,' ERREUR: UNDERFLOW DE STACK: PTSTK=',ptstk
         print*,' VERS L''INSTRUCTION GENEREE NUMERO: ',pt-2            #FR
c        print*,' NEAR GENERATED INSTRUCTION NUMBER: ',pt-2             #GB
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
     + print*,'########PT=',pt,'    ',indir,'[',ygcode(gener(pt)),']   '
     +      ,ygtype(gener(pt)),' ptstk=',ptstk

      if(codop.eq.0)then
        pt=pt+1
        goto 10000
      elseif(ptstk.lt.0)then
        print*,'RUN:ERREUR PROBABLE: ptstk=',ptstk                      #FR
C       print*,'RUN:POSSIBLE ERROR : ptstk=',ptstk                      #GB
        print*,'    codop=',codop
      endif

      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23
     + ,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44
     + ,45,46,47,48,49,50,51,52,53,54
     +),codop
      print*,'####ERREUR CODOP INCONNU ',gener(pt),' EN ',pt            #FR
C     print*,'####ERROR UNKNOWN OPERATING CODE',gener(pt),' AT ',pt     #GB
      print*,'   ##PT=',pt,'    ',indir,'[',ygcode(gener(pt)),']   '
     +      ,ygtype(gener(pt)),' ptstk=',ptstk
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
      elseif(typstk(ptstk).eq.dynamique)then
        rstack(ptstk)=-rstack(ptstk)
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=-dstack(ptstk)
      else
        print*,'ERREUR SUB1 TYP INCONNU',typstk(ptstk)                  #FR
C       print*,'ERROR SUB1 UNKNOWN TYP ',typstk(ptstk)                  #GB
      endif
      pt=pt+1
      goto 10000
c
c
3     continue
      if(debug)print*,' *## add2'
      call ygupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=stack(ptstk-1)+stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=rstack(ptstk-1)+rstack(ptstk)
      elseif(typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=stack(ptstk-1)-stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=rstack(ptstk-1)-rstack(ptstk)
      elseif(typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=stack(ptstk-1)*stack(ptstk)
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=rstack(ptstk-1)*rstack(ptstk)
      elseif(typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        if(stack(ptstk).ne.0)then
          stack(ptstk-1)=stack(ptstk-1)/stack(ptstk)
        else
          print*,'YGRUN: division par ZERO'
          stack(ptstk-1)=sign(iinfo('GRAND'),stack(ptstk-1))
        endif
      elseif(typstk(ptstk).eq.reel)then
        if(rstack(ptstk).ne.0.)then
          rstack(ptstk-1)=rstack(ptstk-1)/rstack(ptstk)
        else
          print*,'YGRUN: division par ZERO'
          rstack(ptstk-1)=sign(rinfo('GRAND'),rstack(ptstk-1))
        endif
      elseif(typstk(ptstk).eq.dynamique)then
        if(rstack(ptstk).ne.0.)then
          rstack(ptstk-1)=rstack(ptstk-1)/rstack(ptstk)
        else
          print*,'YGRUN: division par ZERO'
          rstack(ptstk-1)=sign(rinfo('GRAND'),rstack(ptstk-1))
        endif
      elseif(typstk(ptstk).eq.double)then
        if(dstack(ptstk).ne.0.D00)then
          dstack(ptstk-1)=dstack(ptstk-1)/dstack(ptstk)
        else
          print*,'YGRUN: division par ZERO'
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
      if(debug)then
        print*,' *## expp',typstk(ptstk),rstack(ptstk-1)
        print*,'        stack=',stack(ptstk)
      endif
      if(typstk(ptstk).eq.entier)then
        if(typstk(ptstk-1).eq.entier)then
          stack(ptstk-1)=stack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.reel)then
          rstack(ptstk-1)=rstack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.dynamique)then
          rstack(ptstk-1)=rstack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.double)then
          dstack(ptstk-1)=dstack(ptstk-1)**stack(ptstk)
        else
          print*,'ERREUR EXP TYP INCONNU',typstk(ptstk)
        endif
      else
        call ygupty(typstk,stack,rstack,dstack,ptstk)
        if(typstk(ptstk-1).eq.entier)then
          stack(ptstk-1)=stack(ptstk-1)**stack(ptstk)
        elseif(typstk(ptstk-1).eq.reel)then
          rstack(ptstk-1)=abs(rstack(ptstk-1))**rstack(ptstk)
        elseif(typstk(ptstk-1).eq.dynamique)then
          rstack(ptstk-1)=abs(rstack(ptstk-1))**rstack(ptstk)
        elseif(typstk(ptstk-1).eq.double)then
          dstack(ptstk-1)=dstack(ptstk-1)**dstack(ptstk)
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
      if(typ.eq.dynamique)then
        rmem(stack(ptstk-1))=rstack(ptstk)
        if(debug)print*,' *##     dyn_val=',rstack(ptstk)
     +  ,' en',stack(ptstk-1)
      elseif(typstk(ptstk).eq.entier.or.typstk(ptstk).eq.fentier)then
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
          deb2=max(debstr(ptstk-1),1)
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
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
      elseif(typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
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
      elseif(typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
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
      elseif(typstk(ptstk).eq.dynamique)then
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
          deb1=max(debstr(ptstk),1)
          fin1=mem(stack(ptstk))
        endif
        if(debstr(ptstk-1).le.finstr(ptstk-1))then
          deb2=debstr(ptstk-1)
          fin2=finstr(ptstk-1)
        else
          deb2=max(debstr(ptstk-1),1)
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
          else
            if(mem(stack(ptstk)+i).ne.ichar(' '))then
              result=non
              goto 1300
            endif
          endif
          j=j+1
        enddo
        do jj=j,fin2
          if(mem(stack(ptstk-1)+jj).ne.ichar(' '))then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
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
      elseif(typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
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
      elseif(typstk(ptstk).eq.dynamique)then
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
            print*,'        nbcarac=',mem(gener(pt)+1)
          endif
          stack(ptstk)=mem(gener(pt))
          if(debstr(ptstk).gt.finstr(ptstk))then
            debstr(ptstk)=max(debstr(ptstk),1)
c            finstr(ptstk)=mem(stack(ptstk))
            finstr(ptstk)=mem(gener(pt)+1)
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
            debstr(ptstk)=max(debstr(ptstk),1)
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
      stop 'Internal compiler or interpretor error'
      goto 10000
c
c
19    continue
      if(debug)print*,' *## if_not_goto ',gener(pt+1)
      if(typstk(ptstk).eq.reel)then
        stack(ptstk)=rstack(ptstk)
        typstk(ptstk)=bool
      elseif(typstk(ptstk).eq.dynamique)then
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
      nbpara=gener(pt+1)
      nufonc=gener(pt+2)-500
      if(ptstk-nbpara.lt.0)then
        print*,'FONCIN:ERREUR PROBABLE: ptstk-nbpara=',ptstk-nbpara
        print*,' numero de la fonction=',nufonc
        debug=.true.
      endif
      if(debug)then
        print*,' *## fonction_interne nombre de parametres=',nbpara
     +   ,' numero de la fonction=',nufonc
     +   ,' ptstk=',ptstk
        buf=motcle(nufonc+500,l)
        if(l.gt.0)then
          print*,'    nom de la fonction "',buf(1:l),'"'
        else
          print*,'    FONCTION INCONNU DE MOTCLE:',nufonc+500
        endif
      endif
      pt=pt+2
      goto(2101,2102,2103,2104,2105,2106,2107,2108,2109,2110,2111,2112
     &    ,2113,2114,2115,2116,2117,2118,2119,2120,2121,2122,2123,2124
     &    ,2125,2126,2127 ,2128,2129,2130,2131,2132),nufonc
      print*,'ERROR  FONCTION INTERNE INCONNUE:',nufonc+500
      return
c
2101  continue
c     sinus
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=sin(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk-nbpara+1)=atan(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=atan(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2105  continue
c     arc_tangente_2
      call ygupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=
     +           atan2(float(stack(ptstk-1)),float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk)=min(max(rstack(ptstk),-89.),89.)
        rstack(ptstk)=exp(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=min(max(dstack(ptstk),-300.D00),300.D00)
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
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
      call ygupty(typstk,stack,rstack,dstack,ptstk)
      if(typstk(ptstk).eq.entier)then
        stack(ptstk-1)=mod(stack(ptstk-1),stack(ptstk))
      elseif(typstk(ptstk).eq.reel)then
        rstack(ptstk-1)=mod(rstack(ptstk-1),rstack(ptstk))
      elseif(typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.dynamique)then
        rstack(ptstk)=sign(1.,rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk)=sign(1.D00,dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2113  continue
c     int
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=dstack(ptstk)
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        buf=' '
        j=0
        do i=deb1,fin1
          j=j+1
          buf(j:j)=char(mem(stack(ptstk)+i))
        enddo
        rstack(ptstk)=decod(buf(1:j),k)
        stack(ptstk)=rstack(ptstk)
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
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
        stack(ptstk)=nint(rstack(ptstk))
      elseif(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        buf=' '
        j=0
        do i=deb1,fin1
          j=j+1
          buf(j:j)=char(mem(stack(ptstk)+i))
        enddo
        rstack(ptstk)=decod(buf(1:j),k)
        stack(ptstk)=nint(rstack(ptstk))
      endif
      typstk(ptstk)=entier
      ptstk=ptstk-nbpara+1
      goto 21999

2115  continue
c     min
      do i=1,nbpara-1
        call ygupty(typstk,stack,rstack,dstack,ptstk-nbpara+i+1)
        if(typstk(ptstk).eq.entier)then
          stack(ptstk-nbpara+1)=
     &    min(stack(ptstk-nbpara+1),stack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.reel)then
          rstack(ptstk-nbpara+1)=
     &    min(rstack(ptstk-nbpara+1),rstack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.dynamique)then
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
        call ygupty(typstk,stack,rstack,dstack,ptstk-nbpara+i+1)
        if(typstk(ptstk).eq.entier)then
          stack(ptstk-nbpara+1)=
     &    max(stack(ptstk-nbpara+1),stack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.reel)then
          rstack(ptstk-nbpara+1)=
     &    max(rstack(ptstk-nbpara+1),rstack(ptstk-nbpara+i+1))
        elseif(typstk(ptstk).eq.dynamique)then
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
      elseif(typstk(ptstk).eq.bool.or.typstk(ptstk).eq.fbool)then
        rstack(ptstk)=stack(ptstk)
      elseif(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        buf=' '
        j=0
        do i=deb1,fin1
          j=j+1
          buf(j:j)=char(mem(stack(ptstk)+i))
        enddo
        rstack(ptstk)=decod(buf(1:j),k)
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
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
        dstack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.bool.or.typstk(ptstk).eq.fbool)then
        dstack(ptstk)=stack(ptstk)
      elseif(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        buf=' '
        j=0
        do i=deb1,fin1
          j=j+1
          buf(j:j)=char(mem(stack(ptstk)+i))
        enddo
        rstack(ptstk)=decod(buf(1:j),k)
        dstack(ptstk)=rstack(ptstk)
21180   continue
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=double
      goto 21999

2119  continue
c     aint
      if(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
        rstack(ptstk)=aint(rstack(ptstk))
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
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
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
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
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=dstack(ptstk)
      elseif(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debstr(ptstk).le.finstr(ptstk))then
          deb1=debstr(ptstk)
          fin1=finstr(ptstk)
        else
          deb1=1
          fin1=mem(stack(ptstk))
        endif
        buf=' '
        j=0
        do i=deb1,fin1
          j=j+1
          buf(j:j)=char(mem(stack(ptstk)+i))
        enddo
        if(index(buf(1:j),'t').ne.0)then
          stack(ptstk)=vrais
        elseif(index(buf(1:j),'T').ne.0)then
          stack(ptstk)=vrais
        elseif(index(buf(1:j),'.t').ne.0)then
          stack(ptstk)=vrais
        elseif(index(buf(1:j),'.T').ne.0)then
          stack(ptstk)=vrais
        elseif(index(buf(1:j),'.true.').ne.0)then
          stack(ptstk)=vrais
        elseif(index(buf(1:j),'.TRUE.').ne.0)then
          stack(ptstk)=vrais
        else
          stack(ptstk)=faux
        endif  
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
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
        stack(ptstk)=rstack(ptstk)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
        stack(ptstk)=dstack(ptstk)
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        buf(1:1)=char(min(255,max(0,stack(ptstk))))
        L=1
c        print*,'char:  on alloue :',L+1,' en mem(',debdyn,')'
c     +             ,'   buf="',buf(1:1),'"'
        call aldyalc(mem(debdyn),L+1,ia,'ygrun char')    ! un de plus pour le nombre de caracteres
        if(ia.le.0)then
          print*,'ERREUR CHAR plus de place dans zone dynamique'        #FR
c         print*,'ERROR CHAR no more room in dynamic memory'            #GB
c         liste du super tableau
          call aldyimc(mem(debdyn))
          ptstk=ptstk-nbpara+1
          goto 21999
        endif
        ia=ia+debdyn-1   ! translation d'adresse
c       recopie
        mem(ia)=L  ! NOMBRE DE CARACTERES
        do i=1,L
          mem(ia+i)=ichar(buf(i:i))
        enddo
c       on met la chaine dynamique en pile
        stack(ptstk)=ia
        debstr(ptstk)=1
        finstr(ptstk)=l  ! longueur de la chaine cree
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=chaine
      goto 21999

2123  continue
c     ichar
      stack(ptstk)=mem(stack(ptstk)+1)
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=entier
      goto 21999

2124  continue
c     len
      if(typstk(ptstk).eq.chaine.or.typstk(ptstk).eq.fchaine)then
        if(debug)then
          print*,'   len: ptstk=',ptstk,' stack=',stack(ptstk)
     +          ,'  --> mem=',mem(stack(ptstk))
          print*,' debstr=',debstr(ptstk),' finstr=',finstr(ptstk)
        endif
        if(debstr(ptstk).le.finstr(ptstk))then
          stack(ptstk)=finstr(ptstk)-debstr(ptstk) +1
        else
          stack(ptstk)=mem(stack(ptstk))
        endif
        typstk(ptstk)=entier
      else
        print*,' *##  ERREUR dans LEN: parametre de mauvais type'
        stack(ptstk)=0
        typstk(ptstk)=entier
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
      if(l1 .gt. 256 .or. l2 .gt. 256)then
         debug=.true.
      endif
      if(debug)then
        print*,'     index'
        print*,'     ptstk:',debstr(ptstk),finstr(ptstk)
        print*,'     ptstk-1:',debstr(ptstk-1),finstr(ptstk-1)
        print*,'     l1=',l1,' deb1=',deb1,' fin1=',fin1
        print*,'     l2=',l2,' deb2=',deb2,' fin2=',fin2
        print*,'     ch1="',(char(mem(stack(ptstk-1)+i)),i=1,l1),'"'
        print*,'     ch2="',(char(mem(stack(ptstk)+i)),i=1,l2),'"'
      endif
c     index de la sous chaine 2 dans la chaine 1
      l=0
      if(l1.ge.l2.and.l2.ge.1)then
       do i=1,L1-L2
         do k=1,L2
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
c      debug=.false.
      goto 21999

2126  continue
c     charac
      buf=' '
      if(typstk(ptstk).eq.entier.or.typstk(ptstk).eq.fentier)then
        write(buf,'(i9)')stack(ptstk)
      elseif(typstk(ptstk).eq.bool.or.typstk(ptstk).eq.fbool)then
        write(buf,'(i9)')stack(ptstk)
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.freel)then
cx        write(buf,'(g14.7)')rstack(ptstk)
        call encod(dble(rstack(ptstk)),1.d-6,buf,l)
      elseif(typstk(ptstk).eq.dynamique.or.typstk(ptstk).eq.fdynamique)
     +then
cx        write(buf,'(g14.7)')rstack(ptstk)
        call encod(dble(rstack(ptstk)),1.d-6,buf,l)
      elseif(typstk(ptstk).eq.double.or.typstk(ptstk).eq.fdouble)then
cx        write(buf,'(g27.17)')dstack(ptstk)
        call encod(dstack(ptstk),1.d-16,buf,l)
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        l=longg(buf)
        if(debug)print*,'CHARAC alloue :',l+1 ,'  en mem(',debdyn,')'
        call aldyalc(mem(debdyn),l+1,ia,'ygrun charac')    ! un de plus pour le nombre de caracteres
        if(ia.le.0)then
          print*,'ERREUR CHAR plus de place dans zone dynamique'
c         liste du super tableau
          call aldyimc(mem(debdyn))
          ptstk=ptstk-nbpara+1
          goto 21999
        endif
        ia=ia+debdyn-1   ! translation d'adresse
c       recopie
        mem(ia)=l  ! nombre de caracteres
        do i=1,l
          mem(ia+i)=ichar(buf(i:i))
        enddo
c       on met la chaine dynamique en pile
        stack(ptstk)=ia
        debstr(ptstk)=1
        finstr(ptstk)=l  ! longueur de la chaine cree
      endif
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=chaine
      goto 21999

2127  continue
      print*,' YGRUN 2127 LIBRE'
      ptstk=ptstk-nbpara+1
      typstk(ptstk)=chaine
      goto 21999
      
2128  continue
c     arc_sinus
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=asin(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk-nbpara+1)=asin(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=asin(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2129  continue
c     arc_cosinus
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=acos(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk-nbpara+1)=acos(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=acos(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2130  continue
c     cosinus hyperbolique
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=cosh(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk-nbpara+1)=cosh(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=cosh(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2131  continue
c     sinus hyperbolique
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=sinh(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk-nbpara+1)=sinh(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=sinh(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
      goto 21999

2132  continue
c     tangente hyperbolique
      if(typstk(ptstk).eq.entier)then
        rstack(ptstk-nbpara+1)=tanh(float(stack(ptstk)))
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.reel.or.typstk(ptstk).eq.dynamique)then
        rstack(ptstk-nbpara+1)=tanh(rstack(ptstk))
      elseif(typstk(ptstk).eq.double)then
        dstack(ptstk-nbpara+1)=tanh(dstack(ptstk))
      endif
      ptstk=ptstk-nbpara+1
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
      if(indx.gt.sizio-27)then
         if(ioetiq.eq.5)ioetiq=6
         write(ioetiq,*)(iobuf(i:i),i=1,indx-1)
         indx=1
         iobuf=' '
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      endif
      ityp=typstk(ptstk)
      if(ityp.eq.reel.or.ityp.eq.freel)then
        if(debug)print*,'  ## reel:',rstack(ptstk)
        indx=indx+1
cx        write(iobuf(indx:),'(g14.7)')rstack(ptstk)
cx        l=14
cx        call ygpack(iobuf(indx:indx+l-1),l)
        call encod(dble(rstack(ptstk)),1.d-6,iobuf(indx:),l)
        indx=indx+l
      elseif(ityp.eq.dynamique.or.ityp.eq.fdynamique)then
        if(debug)print*,'  ## dyna:',rstack(ptstk)
        indx=indx+1
cx        write(iobuf(indx:),'(g14.7)')rstack(ptstk)
cx        l=14
cx        call ygpack(iobuf(indx:indx+l-1),l)
        call encod(dble(rstack(ptstk)),1.d-6,iobuf(indx:),l)
        indx=indx+l
      elseif(ityp.eq.double.or.ityp.eq.fdouble)then
        if(debug)print*,'  ## double:',dstack(ptstk)
        indx=indx+1
cx        write(iobuf(indx:),'(g27.17)')dstack(ptstk)
cx        l=27
cx        call ygpack(iobuf(indx:indx+l-1),l)
        call encod(dstack(ptstk),1.d-16,iobuf(indx:),l)
        indx=indx+l
      elseif(ityp.eq.bool.or.ityp.eq.fbool)then
        indx=indx+1
        if(stack(ptstk).ne.non)then
          if(debug)print*,'  ## bool: .TRUE.'
          iobuf(indx:indx)='.true.'
          indx=indx+6
        else
          if(debug)print*,'  ## bool: .FALSE.'
          iobuf(indx:indx)='.false.'
          indx=indx+7
        endif
      elseif(ityp.eq.entier.or.ityp.eq.fentier)then
        if(debug)print*,'  ## entier:',stack(ptstk)
        indx=indx+1
        write(iobuf(indx:),'(i9)')stack(ptstk)
        l=9
        call ygpack(iobuf(indx:indx+l-1),l)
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
          long=min(long,sizio-indx)
          write(forma,'(a1,i4,a3)') '(',long,'a1)'
          write(iobuf(indx:),forma,iostat=iost)
     &     (char(mem(stack(ptstk)+j)),j=debstr(ptstk),finstr(ptstk))
        else
          long=mem(stack(ptstk))
          long=min(long,sizio-indx)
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
        call ygpack(iobuf(indx:indx+l-1),l)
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
          debstr(ptstk)=max(debstr(ptstk),1)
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
          deb1=max(debstr(ptstk),1)
          fin1=mem(stack(ptstk))
        endif
        if(debstr(ptstk-1).le.finstr(ptstk-1))then
          deb2=debstr(ptstk-1)
          fin2=finstr(ptstk-1)
        else
          deb2=max(debstr(ptstk-1),1)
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
          else
            if(mem(stack(ptstk)+i).ne.ichar(' '))then
              result=oui
              goto 2400
            endif
          endif
          j=j+1
        enddo
        do jj=j,fin2
          if(mem(stack(ptstk-1)+jj).ne.ichar(' '))then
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
      if(debug)then
        print*,' *## offset, calcul deplacement pour nombre d''indices='
     +       ,gener(pt+1),' adresse tableau=',gener(pt+2)
        print*,'  debstr=',debstr(ptstk),' finstr=',finstr(ptstk)
     +        ,'  indir=',indir
      endif
      deb1=debstr(ptstk)
      fin1=finstr(ptstk)
      adr1=gener(pt+2)
      nbindi=gener(pt+1)
      if(typ.eq.chaine)then
        if(indir.eq.'*')then
c          nbcar=mem(mem(adr1))
          if(debug)print*,'   mem(adr1+1)=',mem(adr1+1)
          nbcar=mem(adr1+1)
        else
          nbcar=mem(adr1)
        endif
      endif
      if(debug)then
        if(typ.eq.chaine)then
           print*,'   chaine nb carac=',nbcar
        endif
        do i=1,3*nbindi
          print*,'    i=',i,' stack=',stack(ptstk-3*nbindi+i)
        enddo         
      endif
      pt=pt+3
c     les extremas sont dans la pile stack, il y en a 2*nbindi (min:max)
c     les valeurs des indices sont en dessous dans la pile stack, il y en a
c                nbindi
      if(typ.ne.dynamique)then
        idep=1
        ic=1
      else
        idep=nbindi+2
        ic=1
      endif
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
       if(typ.ne.dynamique)then
        if(indic.lt.stack(ptstk+2*(i-nbindi)-1).or.
     &     indic.gt.stack(ptstk+2*(i-nbindi)))then
           print*,' *## offset, calcul deplacement pour nombre'
     +     ,' d''indices=',gener(pt+1),' adresse tableau=',gener(pt+2)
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
     &                  -stack(ptstk+2*(i-nbindi-1)-1)  +1)
        if(typ.eq.chaine)then
          if(debug)print*,' idep=',idep,' ic=',ic,' indic=',indic
          idep=idep+ic*(indic-stack(ptstk+2*(i-nbindi)-1))*nbcar
        else
          idep=idep+ic*(indic-stack(ptstk+2*(i-nbindi)-1))
        endif
       else  ! cas de tableau dynamique
        if(debug)then
          print*,'dyn indic=',indic,' i=',i,' adr1=',adr1
          print*,'mem(adr1)=',mem(adr1)
        endif
        if(indic.lt.1 .or. indic.gt.mem(mem(adr1)+i) )then
           print*,'###debordement dyn de l''indice ',i,
     &     ' qui vaut: ',indic
           print*,' *## maxi=',mem(mem(adr1)+i)
           return
        endif
        if(i.gt.1) ic=ic*( mem( mem(adr1)+mem(mem(adr1))-i+1 ))
        idep=idep+ic*(indic-1)
       endif 
      enddo
c     on decremente la pile
      ptstk=ptstk-3*nbindi
c     on met en sommet de pile le deplacement
      ptstk=ptstk+1
      if(ptstk.gt.mxstk)then
         print*,' OFFSET:ERREUR: OVERFLOW DE STACK ',ptstk
         print*,' A L''INSTRUCTION NUMERO: ',pt
         goto 10000
      endif
      if(typ.ne.chaine.and.typ.ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      else
        if(fin1.lt.deb1)then
          finstr(ptstk)=nbcar
        endif
        debstr(ptstk)=max(deb1,1)
      endif
      if(typ.eq.double)then
        idep= 2*idep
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
      stop 'Internal compiler or interpretor error'
      goto 10000
c
c
27    continue
      nbpara=gener(pt+1)
      print*,'STOP.   PTSTK=',ptstk,' PT=',pt
     +      ,' nombre de parametres:',nbpara
      if(nbpara.ne.0.and.ptstk.gt.0)then
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,buf,lbuf)
       print*,'STOP ',buf(1:lbuf)
      else
       print*,'STOP'
      endif
      pt=pt+2
      ptstk=ptstk-nbpara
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
        if(debug)then
          print*,' pt-1=',pt-1
          print*,'gener(pt)=',gener(pt-1)
        endif
        mem(gener(pt-1))=iretur
      else
        print*,'YGRUN: erreur call sur subroutine non definie',pt
        goto 10000
      endif
      if(debug)print*,' *## on va en:',pt,' on y trouve l''instruction:'
     +      ,gener(pt)
      goto 10000
c
c
29    continue
      print*,pt,'ERREUR INTERP CODOP 29 INEXISTANT'
      stop 'Internal compiler or interpretor error'
      goto 10000
c
c
30    continue
      if(debug)then
       print*,' *## debpro, nombre de parametres en stack:',stack(ptstk)
       print*,'             nombre de parametres attendus:',gener(pt+1)
      endif
      pt=pt+1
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
        if(debug)then
          print*,' *##   adresse parametre',i,'  =',gener(pt)
     +          ,'  valeur',stack(ptstk-n+i-1)
     +          ,' type=',ygtype(typstk(ptstk-n+i-1))
          print*,'    debstr=',debstr(ptstk-n+i-1) 
          print*,'    finstr=',finstr(ptstk-n+i-1) 
     +    ,'--->', gener(pt)+1
        endif
        if(typstk(i).ne.dynamique)then   
          mem(gener(pt))=stack(ptstk-n+i-1)
        else
          mem(gener(pt))=mem(stack(ptstk-n+i-1))
     +                   +mem(mem(stack(ptstk-n+i-1))) +1
          print*,'            param dynam mem=',mem(gener(pt))
        endif
        mem(gener(pt)+1)=finstr(ptstk-n+i-1)  ! nombre de caracteres
      enddo
      pt=pt+1
      if(debug)then
        j=0
        do i=ptstk-n,ptstk-1
          j=j+1
          print*,' *##',j,'  stack=',stack(i),rstack(i),dstack(i)
     +        ,'  type=',typstk(i),ygtype(typstk(i))
        enddo
      endif
      ptstk=ptstk-n-1
      goto 10000
c
c
31    continue
c     [ranger]
      if(debug)print*,' *## ranger en',gener(pt+1),mem(gener(pt+1))
c     range le sommet de pile a l'adresse dans gener(pt+1) et decremente la pile
      pt=pt+1
      if(indir.eq.'*')then
c       indirection
        if(typ.eq.entier.or.typ.eq.fentier)then
          mem(mem(gener(pt)))=stack(ptstk)
        elseif(typ.eq.reel.or.typ.eq.freel)then
          rmem(mem(gener(pt)))=rstack(ptstk)
        elseif(typ.eq.dynamique.or.typ.eq.fdynamique)then
          rmem(mem(mem(gener(pt))))=rstack(ptstk)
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
        elseif(typ.eq.dynamique.or.typ.eq.fdynamique)then
          rmem(mem(gener(pt)))=rstack(ptstk)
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
        print*,' *## wait:on attend ',second,' seconde(s)'
c        call cal_$sec_to_clock(second,clock)
c        call time_$wait(int2(0),clock,ist)
      elseif(second.eq.0)then
       call wchars('*## wait sur la console, tapez (rc)')
       call rchars('*##'//char(7)//char(7)//char(7)//char(7)//'?',buf,i)
      endif
      pt=pt+1
      goto 10000
c
c
33    continue
      print*,pt,'ERREUR INTERP CODOP 33 INEXISTANT'
      stop 'Internal compiler or interpretor error'
      goto 10000
c
c
34    continue
      print*,pt,'ERREUR INTERP CODOP 34 INEXISTANT'
      stop 'Internal compiler or interpretor error'
      return
c
c
35    continue
      print*,pt,'ERREUR INTERP CODOP 35 INEXISTANT'
      stop 'Internal compiler or interpretor error'
      goto 10000
c
c
36    continue
c     [pushta]
      if(debug)then
        print*,' *## push_id_tableau ',gener(pt+1),' type=',typ
        print*,'    stack()=',stack(ptstk),' indir=',indir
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
          stack(ptstk)=mem(mem(gener(pt)) + stack(ptstk)-1 )
        elseif(typ.eq.reel.or.typ.eq.freel)then
          rstack(ptstk)=rmem( mem(gener(pt)) + stack(ptstk)-1 )
        elseif(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'*dpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +          ,' mem=',mem(gener(pt))
c     +          ,' index=',    (mem(gener(pt)) + stack(ptstk)-2)/2+1
          dstack(ptstk)=dmem((mem(gener(pt)) + stack(ptstk)-2)/2+1 )
        elseif(typ.eq.chaine.or.typ.eq.fchaine)then
c          print*,'*cpushta gener=',gener(pt),' stack=',stack(ptstk)
c     +          ,' mem=',mem(gener(pt))
c     +          ,' index=',    mem(gener(pt)) + stack(ptstk)-1
          stack(ptstk)= mem(gener(pt)) + stack(ptstk)-1
          if(debug)then
            print*,'      debstr=',debstr(ptstk),debstr(ptstk+1)
            print*,'      finstr=',finstr(ptstk),finstr(ptstk+1)
          endif
          if(debstr(ptstk+1).gt.finstr(ptstk+1))then
            debstr(ptstk)=max(debstr(ptstk),1)
            finstr(ptstk)=finstr(ptstk)
          else
            debstr(ptstk)=debstr(ptstk+1)
            finstr(ptstk)=finstr(ptstk+1)
          endif
          if(debug)then
            print*,'      resolu*  debstr=',debstr(ptstk)
            print*,'      resolu*  finstr=',finstr(ptstk)
          endif
        elseif(typ.eq.dynamique.or.typ.eq.fdynamique)then
          if(debug)then
            print*,'*dyn_pushta gener=',gener(pt),' stack=',stack(ptstk)
     +          ,' mem=',mem(gener(pt))
     +          ,' index=',    mem(gener(pt)) + stack(ptstk)-1
          endif
          rstack(ptstk)=rmem( mem(mem(gener(pt))) + stack(ptstk)-1 )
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
            debstr(ptstk)=max(debstr(ptstk),1)
            finstr(ptstk)=mem(gener(pt))
          else
            debstr(ptstk)=debstr(ptstk+1)
            finstr(ptstk)=finstr(ptstk+1)
          endif
          if(debug)then
            print*,'      resolu  debstr=',debstr(ptstk)
            print*,'      resolu  finstr=',finstr(ptstk)
          endif
        elseif(typ.eq.dynamique.or.typ.eq.fdynamique)then
          if(debug)then
            print*,'pt=',pt
            print*,'dyn_pushta gener=',gener(pt),' stack=',stack(ptstk)
     +            ,' index=',stack(ptstk)-1                            
          endif
          rstack(ptstk)=rmem( mem(gener(pt)) +stack(ptstk)-1 )
          if(debug)print*,'   rstack=',rstack(ptstk)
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
     +   ,' stack=',stack(ptstk)
      pt=pt+1
c     on ne fait pas l'incrementation de ptstk, car elle a ete faite
c     par offset qui est toujours effectue avant pushad
      if(indir.eq.'*')then
c       indirection
        if(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'*dpush_ad_tab stack=',stack(ptstk),' gener=',gener(pt)
c     + ,' mem=',mem(gener(pt)),' index=',mem(gener(pt)) + stack(ptstk)
          stack(ptstk)=mem(gener(pt)) + stack(ptstk)-2
        elseif(typ.eq.dynamique.or.typ.eq.fdynamique)then
          stack(ptstk)=mem(mem(gener(pt))) + stack(ptstk)-1
        else
          stack(ptstk)=mem(gener(pt)) + stack(ptstk)-1
        endif
        if(typ.eq.chaine.or.typ.eq.fchaine)then
          if(debstr(ptstk).gt.finstr(ptstk))then
            debstr(ptstk)=max(debstr(ptstk),1)
            finstr(ptstk)=mem(mem(gener(pt)))
          endif
        endif
      else
c       adressage normal
        if(typ.eq.double.or.typ.eq.fdouble)then
c          print*,'dpush_ad_tab stack=',stack(ptstk),' gener=',gener(pt)
c     +            ,' index=',gener(pt) + stack(ptstk)-2
          stack(ptstk)=gener(pt) + stack(ptstk)-2
        elseif(typ.eq.dynamique.or.typ.eq.fdynamique)then
          stack(ptstk)=mem(gener(pt)) + stack(ptstk)-1
c          print*,'dypush_ad_tab stack=',stack(ptstk),' gener=',gener(pt)
c     +          ,'index=',mem(gener(pt)) + stack(ptstk)-1
        else
          stack(ptstk)=gener(pt) + stack(ptstk)-1
        endif
        if(typ.eq.chaine.or.typ.eq.fchaine)then
          if(debstr(ptstk).gt.finstr(ptstk))then
            debstr(ptstk)=max(debstr(ptstk),1)
            finstr(ptstk)=mem(gener(pt))
          endif
        endif
      endif
      if(debug)then
        print*,'               stack=',stack(ptstk)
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
        do i=1,stack(ptstk)
          print*,i,' type=',typstk(ptstk-i)
        enddo
      endif
      pt=pt+1
      call ygfort(mem,rmem,dmem,sizmem,typstk(ptstk-stack(ptstk))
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
          iobuf=' '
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
        print*,' debstr=',debstr(ptstk),' finstr=',finstr(ptstk)
      endif
      ityp=typ
      if(typ.ne.chaine.and.typ.ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      else   ! remise a blanc de la chaine
        do j=debstr(ptstk),finstr(ptstk)
          mem(stack(ptstk)+j)=ichar(' ')
        enddo
      endif
      signee=1.D00
      rval=0
4500  continue
      if(indx.gt.sizio)then
        if(ioetiq.eq.6)ioetiq=5
        read(ioetiq,'(a)',end=9997,err=9998)iobuf
        if(debug)print*,'iobuf="',iobuf,'"'
        indx=1
      endif
      if((iobuf(indx:indx).eq.' '.or.iobuf(indx:indx).eq.',')
     + .and.typ.ne.chaine.and.typ.ne.fchaine)then
        indx=indx+1
        goto 4500
      endif
      if(iobuf(indx:indx).eq.'-'
     + .and.typ.ne.chaine.and.typ.ne.fchaine)then
        signee=-signee
        indx=indx+1
        goto 4500
      elseif(iobuf(indx:indx).eq.'+'
     + .and.typ.ne.chaine.and.typ.ne.fchaine)then
        indx=indx+1
        goto 4500
      endif
      ptbuf=indx
      sizden=0
      if(ityp.ne.chaine.and.ityp.ne.fchaine)then
        if(.not.xgnumm(iobuf))then   ! xgnumm decode un nombre
c         c'est une chaine ou un booleen
          rval=faux
          if( iobuf(indx:).eq.'.true.'
     +    .or.iobuf(indx:).eq.'.TRUE.'
     +    .or.iobuf(indx:).eq.'.t.'
     +    .or.iobuf(indx:).eq.'.T.'
     +    )then
            rval=vrais
          endif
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
      elseif(ityp.eq.dynamique.or.ityp.eq.fdynamique)then
        if(debug)print*,'  ## dynamique:',rval
        rmem(stack(ptstk))=rval
      elseif(ityp.eq.chaine.or.ityp.eq.fchaine)then
        if(debug)then
          print*,'        debstr=',debstr(ptstk)
          print*,'        finstr=',finstr(ptstk)
        endif 
        do j=debstr(ptstk),finstr(ptstk)
          if(indx.le.sizio)then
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
c      print*,'conc2:  on alloue :',l+1 ,'  en mem(',debdyn,')'
      call aldyalc(mem(debdyn),l+1,ia,'ygrun conc2')    ! un de plus pour le nombre de caracteres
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
      if(debug)then
        print*,'ptstk=',ptstk,' stack=',stack(ptstk)
     +        ,' deb=',debstr(ptstk),' fin=',finstr(ptstk)
      endif
      pt=pt+1
      goto 10000

48    continue    ! substr
      if(debug)then
        print*,' *## substr ',stack(ptstk-1),':',stack(ptstk)
     +        ,'  indir=',indir
      endif
      if(indir.eq.'*')then
        debstr(ptstk-1)=mem(stack(ptstk-1))
        finstr(ptstk-1)=mem(stack(ptstk))
      else
        debstr(ptstk-1)=stack(ptstk-1)
        finstr(ptstk-1)=stack(ptstk)
      endif
      debstr(ptstk)=debstr(ptstk-1)
      finstr(ptstk)=finstr(ptstk-1)
      debstr(ptstk+1)=debstr(ptstk)
      finstr(ptstk+1)=finstr(ptstk)
c      debstr(ptstk)=0
c      finstr(ptstk)=-1
c      print*,'   debstr=',debstr(ptstk),' finstr=',finstr(ptstk)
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
51    continue
c     [graphique]
      call yggraph(gener,sizgen,mem,rmem,dmem,sizmem,start
     +    ,stack,rstack,dstack,typstk,debstr,finstr
     +    ,ptstk,pt,contexte,indir,debdyn,ires)
      tete_liste=0
      size_liste=0
      if(ires.eq.0)goto 10000
      return
       
52     continue
c      pause
      nbpara=gener(pt+1)
      if(debug)print*,'PAUSE.   PTSTK=',ptstk,' PT=',pt
     +      ,' nombre de parametres:',nbpara
      if(nbpara.ne.0)then
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,buf,lbuf)
       call wchars('PAUSE '//buf(1:lbuf))
      endif
      pt=pt+2
      ptstk=ptstk-nbpara
      lect=iinfo('L')
      call wchars('.... PAUSE: "Q" --> Quit; "/" --> Tilt;'
     +    // ' (RC) --> Continue' // ' "I" --> Interactif'
     +    // ' "D"  DEBUG' // ' "H"  HARDCOPY')
      buf=' '
      i=1
      call rchars('?',buf,i)
      i=longg(buf)
      if(i.le.0)goto 10000
      if(buf(1:1).eq.'Q'.or.buf(1:1).eq.'q')then
        if(tracet.gt.6)then
          close (tracet)
        endif
        call enddev(0)
        stop 'Demande dans Pause'
      elseif(buf(1:1).eq.'H'.or.buf(1:1).eq.'h')then
        call hardcp(0,0)
      elseif(buf(1:1).eq.'D'.or.buf(1:1).eq.'d')then
        debug=.true.
      elseif(buf(1:1).eq.'I'.or.buf(1:1).eq.'i')then
        if(existc)then ! si il y a un curseur
          infile=non 
          outfil=ptout
          nuetiq=consol
          ident='interactif;'
          sizden=11
          return
        else
          call wchars('ON NE PEUT PAS PASSER EN INTERACTIF CAR IL '
     +        //'N''Y A PAS DE SOURIS.....')
          call dring
        endif
      elseif(buf(1:1).eq.'/')then
        call tilt
      endif
      goto 10000

53    continue
c     add_liste
      if(size_liste.eq.0.or.tete_liste.eq.0)then
        k=maxref      ! taille du bloc alloue
        call aldyalc(m,k,tete_liste,'Liste de valeurs')
        if(tete_liste.eq.0)then
          print*,'ERREUR ADD_LISTE plus de place dans zone dynamique'   #FR
c         print*,'ERROR ADD_LISTE no more room in dynamic memory'       #GB
c         liste du super tableau
          call aldyimc(m)
          ptstk=ptstk-nbpara+1
          goto 10000
        endif
        size_liste=0
        m(tete_liste)=k  ! taille du bloc alloue
      endif
      indx=size_liste
      indx=indx+1
      if(debug)then
        print*,' *## add liste 1 variable '
        print*,' *##        type=',typstk(ptstk)
     +                 ,' stack=',stack(ptstk)
        print*,' *##         indx=',indx
        print*,' *##  size_liste=',size_liste
        print*,' *##  tete_liste=',tete_liste 
     +             ,' max_liste=',m(tete_liste)
        print*,' *## Liste=',(xm(tete_liste+i),i=1,size_liste)
      endif
      if(indx.ge.m(tete_liste))then
        print*,'add_liste: indx',indx,' > ',m(tete_liste),' on agrandi'
        call aldyalc(m,2*m(tete_liste),i,'Liste de valeurs')
        m(i)=2*m(tete_liste)
        do k=1,m(tete_liste)-1
          xm(i+k)=xm(tete_liste+k)
        enddo
        call aldydl(m,tete_liste)
        tete_liste=i
        if(debug)then
          print*,' *##  NEW tete_liste=',tete_liste 
     +             ,' max_liste=',m(tete_liste)
        endif
      endif
      if(typstk(ptstk).ne.chaine.and.typstk(ptstk).ne.fchaine)then
        debstr(ptstk)=0
        finstr(ptstk)=-1
      endif
      ityp=typstk(ptstk)
      if(ityp.eq.reel.or.ityp.eq.freel)then
        if(debug)print*,'  ## reel:',rstack(ptstk)
        xm(tete_liste+indx)=min(rstack(ptstk),2.**30)  
      elseif(ityp.eq.dynamique.or.ityp.eq.fdynamique)then
        if(debug)print*,'  ## dyna:',rstack(ptstk)
        xm(tete_liste+indx)=min(rstack(ptstk),2.**30)  
      elseif(ityp.eq.double.or.ityp.eq.fdouble)then
        if(debug)print*,'  ## double:',dstack(ptstk)
        xm(tete_liste+indx)=min(dstack(ptstk),2.d0**30)  
      elseif(ityp.eq.entier.or.ityp.eq.fentier)then
        if(debug)print*,'  ## entier:',stack(ptstk)
        xm(tete_liste+indx)=min(stack(ptstk),2**30)  
      elseif(ityp.eq.bool.or.ityp.eq.fbool)then
        print*,'################ bug: add_listee, mauvais type:',ityp
        print*,'  ## logical:',stack(ptstk)
      elseif(ityp.eq.chaine.or.ityp.eq.fchaine)then
        print*,'################ bug: add_liste, mauvais type:',ityp
        print*,'  ##     string= "'
     +     ,(char(mem(stack(ptstk)+j)),j=1,mem(stack(ptstk))),'"'
        print*,'  debstr=',debstr(ptstk)
        print*,'  finstr=',finstr(ptstk)
      elseif(ityp.eq.adress)then
        print*,'################ bug: add_liste, mauvais type:',ityp
        print*,' *## adresse:',stack(ptstk)
      else
        print*,'################ bug: add_liste, type inconnu:',ityp
      endif
      size_liste=indx
      ptstk=ptstk-1
      pt=pt+1
      goto 10000

54    continue
      nbpara=gener(pt+1)
      print*,'INQUIRE    nbpara=',nbpara
      if(debug)print*,'   pt',pt,' ptstk',ptstk
      do i=2*nbpara,1,-2     ! doublets  (motcle operande)
        if(debug)then
          print*,'   i',i,' ptstk',ptstk-i+1
          print*,'      stack',stack(ptstk-i+1)
          print*,'      typstk=',typstk(ptstk-i+1)
          print*,'      typ chaine=',chaine
        endif
        buf= motcle(stack(ptstk-i+1),l)
        print*,'      nom du mot cle "',buf(1:l),'"'
        if(typstk(ptstk-i+2).eq.chaine)then
          if(debug)then
            print*,'      debstr=',debstr(ptstk-i+2)
            print*,'      finstr=',finstr(ptstk-i+2)
          endif
          k=0
          do j=debstr(ptstk-i+2),finstr(ptstk-i+2)
            k=k+1
            namfil(k:k)=char(mem(stack(ptstk-i+2)+j))
          enddo
          print*,'       string "',namfil(1:k),'"'
        else
          print*,'        adresse=',stack(ptstk-i+2)
          if( typstk(ptstk-i+2).eq.entier
     +      .or.typstk(ptstk-i+2).eq.fentier)then
c              mem(stack(ptstk-i+2))=
          elseif(typstk(ptstk-i+2).eq.reel
     +         .or.typstk(ptstk-i+2).eq.freel)then
c              rmem(stack(ptstk-i+2))=
          endif
        endif
      enddo
      pt=pt+2
      ptstk=ptstk-2*nbpara
      goto 10000

       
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

