       program visu
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      include 'prefix.ins'
      include 'bds_petit.ins'
      include 'td2d.ins'
      include 'genere.ins'
      integer mxgen,mxmem,dynmem
      parameter(mxgen=30000,mxmem=300000,dynmem=250000)

      integer admem,adgen
      character*131 carte
      character*128 namfil
      character*16  initfil
      integer ia,i,start,choix,ll,llc,lli
      logical exst,exsti
      integer longg
      external longg
      ll=0

      CALL ESPION('VISU_PETIT')
c      print*,'Recherche les menus dans l''environement de $MDLIB'      #FR
c     print*,'We look for menus throught the environement of $MDLIB'    #GB
      call getenvc('MDLIB'//char(0), prefix, len(prefix), lprefix)
      if(lprefix.le.0)then
       print*,'Cherche les menus dans l''environement de $me'           #FR
c      print*,'We look for menus throught the environement of $me'      #GB
       call getenvc('me'//char(0), prefix, len(prefix), lprefix)
       if(lprefix.le.0)then
        print*,'Cherche les menus dans l''environement de $ME'          #FR
c       print*,'We look for menus throught the environement of $ME'     #GB
        call getenvc('ME'//char(0), prefix, len(prefix), lprefix)
        if(lprefix.le.0)then
          print*,'Cherche les menus dans l''environement de $ms'        #FR
c         print*,'We look for menus throught the environement of $ms'   #GB
          call getenvc('ms'//char(0), prefix, len(prefix), lprefix)
          if(lprefix.le.0)then
            print*,'Cherche les menus dans l''environement de $MS'      #FR
c           print*,'We look for menus throught the environement of $MS' #GB
            call getenvc('MS'//char(0), prefix, len(prefix), lprefix)
            if(lprefix.le.0)then
              print*,'ERROR, VOUS N''AVEZ PAS LE CONTEXTE DE MODULEF!!!'#FR
              print*,'EN PARTICULIER:'                                  #FR
     +          ,' NI "ME" NI "MS" ni "MDLIB" NE SONT DEFINIES'         #FR
             print*,'Or on rechechera les boutons et les menus sous les'#FR
     +          ,' directories  $ME/include/  ou $MS/include ou $MDLIB/'#FR
c            print*,'ERROR,YOU HAVE NOT THE MODULEF SOFTWARE CONTEXT!!!'#GB
c             print*,'PARTICULARY:'                                     #GB
c    +          ,' neither "ME" nor "MS" nor "MDLIB" ARE DEFINED'       #GB
C            print*,'We search for buttons and menus under directories:'#GB
C    +          ,'   $ME/include/ or $MS/include or $MDLIB/'            #GB
              stop  'VISU: Variable modulef non definie'                #FR
C             stop  'VISU: Undefined Modulef variable'                  #GB
            endif
          endif
        endif
       endif
       prefix(lprefix+1:)='/include'
       lprefix=lprefix+8
      endif
      prefix(lprefix+1:)='/'
      lprefix=lprefix+1
    
c      print*,'DEBUT DE VISU_PETIT avec Prefix="',prefix(1:lprefix),'"' #FR
c      print*,'ATTENTION CE PREFIX EST LE CHEMIN DE RECHERCHE POUR'     #FR
c    +      ,' LES MENUS ET LES BOUTONS'                                #FR
      print*,'DEBUT DE VISU_PETIT avec super tableau de:',lm,' mots'    #FR
c     print*,'BEGINING VISU (PPYG) with Prefix="',prefix(1:lprefix),'"' #GB
c     print*,'WARNING THAT PREFIX IS THE SEARCH PATH FOR MENUS AND'     #GB
c    +      ,' BUTTONS'                                                 #GB
c     print*,'    Size of the super array:',lm,' words'                 #GB
      print*,'              Version du 17/6/1998'  
      call initis(m,1000,0,0) ! init de bd pour modulef   pour les iinfo
      call aldyin(m,lm)       ! init allocateur Hecht 
           
c     memoire pour code genere
      call aldyalc(m,mxgen,adgen,'PPYG memoire code genere')
c     memoire pour les variables
      call aldyalc(m,mxmem,admem,'PPYG memoire des variables')
c     liste du super tableau
c      call aldyimc(m)

c     taille memoire utilisee
      m(admem)=1
c     adresse premiere instruction
      m(adgen)=0
c     taille du code genere
      m(adgen+1)=2
         
      
      outfil=0
      debug=.false.
      tracet=0
      nuetiq=consol
      choix=0
      i=1
      call rintg(' DEBUG?  1=NON',i,0,1)                                #FR
c     call rintg(' DEBUG?  1=NO',i,0,1)                                 #GB
      debug= i.eq.0
      initfil='YG.rc'   ! Fichier d'initialisation standart
      lli=longg(initfil)
      inquire(file=initfil(1:lli),exist=exsti)
      infile=oui
      namfil=' '
      call trace(' ',tracet)
      call wchars('Donnez le nom du fichier de commandes')              #FR
      call wchars('   si (RC) --> passe en interactif')                 #FR
      call wchars('   si erreur d''ouverture --> console')              #FR
      ll=0
      call rchars('Nom du fichier de commandes?',namfil,ll)             #FR
c     call wchars('Enter the commands file name')                       #GB
c     call wchars('   if (RC) --> switch on interactif mode')           #GB
c     call wchars('   if open fail --> consol')                         #GB
c     call rchars('Commands file name?',namfil,ll)                      #GB
      ll=longg(namfil)
      if(exsti)then  ! si fichier d'initialisation
        call wchars('Le fichier d''initialisation standart "YG.rc"'     #FR
     +                 //' existe. On l''execute')                      #FR
c       call wchars('The standard initialisation file "YG.rc"'          #GB
c    +                 //' exist. We execute it')                       #GB
        nuetiq=20  ! etiquette speciale pour revenir
        open(nuetiq,file=initfil(1:lli),err=1,status='OLD')
        carte=' '
        call ygcomp(m(adgen),mxgen,m(admem),xm(admem),dm(admem/2+1)
     +     ,mxmem,nuetiq,carte)
      else
        call wchars('   Le fichier d''initialisation standart "YG.rc"'  #FR
     +                 //' n''existe pas')                              #FR
c       call wchars('   The standard initialisation file "YG.rc"'       #GB
c    +                 //' does not existe')                            #GB
      endif
1     continue
      carte=' '
      if(ll.le.0)then     ! interactif
        nuetiq=consol
        carte='interactif;'
      else
        exst=.true.
        inquire(file=namfil(1:ll),exist=exst)
        if(.not.exst)then    ! console
          nuetiq=consol
          call wchars(' Fichier de commandes inexistant "'                  #FR
c         call wchars(' Unknown commands file "'                            #GB
     +              //namfil(1:ll)//'"'
     +              //' On reste sur la console')                           #FR
c    +              //' We stay on consol')                                 #GB
        else
          nuetiq=20
          open(nuetiq,file=namfil(1:ll),err=1,status='OLD')
          if(tracet.ne.0)then
            write(tracet,*)' include ''',namfil(1:ll),''''
          endif
        endif
      endif
      call ygcomp(m(adgen),mxgen,m(admem),xm(admem),dm(admem/2+1)
     +     ,mxmem,nuetiq,carte)
      if(  ident(1:sizden).eq.'interactif;'  
     +.and.infile.eq.non
     +.and.outfil.eq.ptout
     +.and.nuetiq.eq.consol)then  ! passage en interactif pour 'PAUSE'
        ll=-1
        goto 1
      endif
      call aldydl(m,adgen)
      call aldydl(m,admem)
c     liste du super tableau
      call aldyimc(m)
      call enddev(abs(devic))
      stop ' STOP VISU_PETIT'
                          
cccccccccccccccccccccccccccccc  partie inutilisee ccccccccccccccccccccccccccccc

c     allocation des bonnes tailles
c     liste du super tableau
      call aldyimc(m)
      print*,'PPYG: Allocation de la memoire',admem,m(admem)
c     dynmem  mots de memoire dynamique
      call aldyalc(m,m(admem)+dynmem,ia,'PPYG memoire dynamique')
      do i=1,m(admem)
        m(ia+i-1)=m(admem+i-1)
      enddo
      call aldydl(m,admem)
      admem=ia
      
      print*,'###################### PPYG RUN ########################'
      print*,'PPYG: Allocation du genere',adgen,m(adgen),m(adgen+1)
      call aldyalc(m,m(adgen+1),ia,'PPYG memoire du genere')
      do i=1,m(adgen+1)
        m(ia+i-1)=m(adgen+i-1)
      enddo
      call aldydl(m,adgen)
      adgen=ia
         
      if(m(admem).le.mxmem)then
         start=0
         call ygrun(m(adgen),m(adgen+1)
     +       ,m(admem),xm(admem),dm(admem/2+1),m(admem)+dynmem,start)
      else
        print*,'PPYG:pas assez de place en memoire pour interpretation:'
     &          ,m(admem+1)
      endif
      call aldydl(m,adgen)
      call aldydl(m,admem)
c     liste du super tableau
      call aldyimc(m)
      call enddev(abs(devic))
      stop ' STOP DE VISU (PPYG)'
      end
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine ygfort(mem,rmem,dmem,sizmem,typpil,pile,nbpara)
      integer sizmem,mem(sizmem)
      real rmem(sizmem) 
      double precision dmem(sizmem/2)
      integer nbpara,pile(nbpara),typpil(nbpara)

      include 'td2d_params.ins'
      character*256 name
      integer nbcara,i
                  
c      do i=1,nbpara
c        print*,'pile(',i,')=',pile(i),'  type(',i,')=',typpil(i)
c      enddo
      if(typpil(1).eq.chaine)then
        nbcara=mem(pile(1))
      else
        call wchars('YGFORT:ERREUR IL FAUT UNE STRING EN 1er PARAMETRE')#FR
c       call wchars('YGFORT: ERROR WE NEED A STRING AS FIRST PARAMETER')#GB
        return
      endif
      do i=1,nbcara
        name(i:i)=char(mem(pile(1)+i))
      enddo
      
c      if(nbcara.gt.0)print*,' name="',name(1:nbcara),'"'
      if(name(1:nbcara).eq.'truc')then
        if(nbpara-1.ne.3)then
          print*,'############### erreur dans fortran nombre de'        #FR
     +      ,' parametres ',nbpara-1,' different de celui attendu: 3'   #FR
          print*,' pour l''appel a "',name(1:nbcara),'"'                #FR
C         print*,'############### error in fortran: the number of'      #GB
C    +      ,' parameters ',nbpara-1,' is different from: 3'            #GB
C         print*,' in calling "',name(1:nbcara),'"'                     #GB
        else
          call truc(rmem(pile(2)),mem(pile(3)),mem(pile(4)))
        endif
      elseif(name(1:nbcara).eq.'surf')then
        if(nbpara-1.ne.4)then
          print*,'############### erreur dans fortran nombre de'        #FR
     +      ,' parametres ',nbpara-1,' different de celui attendu: 4'   #FR
          print*,' pour l''appel a "',name(1:nbcara),'"'                #FR
C         print*,'############### error in fortran: the number of'      #GB
C    +      ,' parameters ',nbpara-1,' is different from: 4'            #GB
C         print*,' in calling "',name(1:nbcara),'"'                     #GB
        else
          call surf(mem(pile(2)),mem(pile(3)),mem(pile(4))
     +                         ,rmem(pile(5)))
        endif
      elseif(name(1:nbcara).eq.'curv')then
        if(nbpara-1.ne.3)then
          print*,'############### erreur dans fortran nombre de'        #FR
     +      ,' parametres ',nbpara-1,' different de celui attendu: 3'   #FR
          print*,' pour l''appel a "',name(1:nbcara),'"'                #FR
C         print*,'############### error in fortran: the number of'      #GB
C    +      ,' parameters ',nbpara-1,' is different from: 3'            #GB
C         print*,' in calling "',name(1:nbcara),'"'                     #GB
        else
          call curv(mem(pile(2)),mem(pile(3)),rmem(pile(4)))
        endif
      else
        call wchars('############### ERREUR DANS FORTRAN: NOM INCONNU'  #FR
c       call wchars('############### ERROR IN FORTRAN: UNKNOWN NAME'    #GB
     +        //' "'//name(1:nbcara)//'"')
      endif
      end
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine surf(dim,nu,nv,vec)
      integer dim,nu,nv
      real vec(3)
      integer i
c      print*,'dim=',dim,' nu=',nu,' nv=',nv,' val=',(vec(i),i=1,dim)
      end
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine curv(dim,nu,vec)
      integer dim,nu
      real vec(3)
      integer i
      print*,'nu=',nu,' dim=',dim,' val=',(vec(i),i=1,dim)
      end
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine truc(mat,n,m)
      integer m,n
      real mat(n,m)
                 
      integer i,j

      print*,' subroutine truc :'
      print*,' parametre1=',mat(1,1)
      print*,' parametre2=',n
      print*,' parametre3=',m
      do i=1 , n
        do j=1 , m
          print*,'mat(',i,',',j,')=',mat(i,j)
        enddo
      enddo
      print*,'on va mofifier la matrice'
      do i=1 , n
        do j=1 , m
          if(mat(i,j).ne.0.)then
            mat(i,j)=1./mat(i,j)
          endif
        enddo
      enddo
      end
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine future(stack,pstack,n,ind,maxrgl,
     +                   elemen,act,tgoto,tscan)
c      cherche les premiers terminaux possibles a un instant donne
      integer n,stack(n),pstack,ind,maxrgl
      integer  elemen(maxrgl),act(maxrgl),tgoto(maxrgl),tscan(maxrgl)
c=============================================================================
      integer i,ppile,mxpile
      parameter (mxpile = 256)
      integer pile(mxpile)
      integer indx,ptbut,token
      logical bool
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
      elseif(elemen(indx).gt.0)then
c       terminaux 
        if(pterm.lt.mxterm)then
          pterm=pterm+1
          termin(pterm)=elemen(indx)
        else
          call dump1(termin,pterm)
          termin(pterm)=elemen(indx)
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
c      elseif(tscan(indx).lt.0)then
c        ppile=ppile+1
c        if(ppile.gt.mxpile)goto 9998
c        pile(ppile)=pile(ppile-1)
c        pile(ppile-1)=tscan(indx)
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
c      print*,'future:underflow de la pile. On attend:'
      call dump1(termin,-pterm)
      return
c
c
9998  continue
      print*,'future:overflow de la pile'
      call dump1(termin,-pterm)
      end
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine dump1(term,nbterm)
      integer nbterm,term(*)
c         si nbterm < 0  on force le print, sinon on tasse

      integer vide,array,label,proc
      parameter(array=2,label=3,proc=4,vide=-1)
c
      integer i,j,k,l,indx
      external pticod
      integer pticod
c
c
      character*131 buf
c
      integer p,pterm

      integer typ,icod,lcod,litm,rflx
      character*64 cod,itm
      logical etaon,etaact,etaaff,find
      real vval
      character*2 tab(11)

      include 'yg_mots_cles.ins'

      data tab/'**','>=','<=','<>','> ','< ','==',' |',' &',' ~','//'/

      if(nbterm.eq.0)return
      pterm=abs(nbterm)
c     tassement : on ellimine les doubles
      call heapi(term,pterm)
      j=0
      do i=2,pterm
        term(i-j)=term(i)
        if(term(i-j-1).eq.term(i-j))then
          j=j+1
        endif
      enddo
      pterm=pterm-j
      if(nbterm.gt.0)then   ! tassement seul 
        nbterm=pterm
        return
      endif
c
      if(pterm.le.0)return
      print*,'................on attend:'
      indx=1
      buf=' '
      do  p=1,pterm
c       recherche du mot-cle
        find=.false.
        do j=1,nbcles
          if(abs(val(j)).eq.term(p))then
            find=.true.
            if(indx+nbc(j).gt.80)then
              print*,buf(1:indx-1)
              indx=1
            endif
            do  k=1,nbc(j)
              buf(indx+k-1:indx+k-1)=cles(adr(j)+k-1)
            enddo
            indx=indx+nbc(j)
          endif
        enddo
        do j=1,nbspc
          if(valspc(j).eq.term(p))then
            find=.true.
            buf(indx:indx)=specia(j:j)
            indx=indx+1
          endif
        enddo
        if(term(p).eq.400)then
          find=.true.
          buf(indx:)='ID'
          indx=indx+2
        elseif(term(p).eq.401)then
          find=.true.
          buf(indx:)='STRING'
          indx=indx+6
        elseif(term(p).ge.300.and.term(p).le.311)then
          find=.true.
          if(term(p).eq.300)then
            buf(indx:)='NOMBRE'
            indx=indx+6
          else
            buf(indx:)=tab(term(p)-300)
            indx=indx+2
          endif
        endif
        if(find)then
          if(indx.ge.80-1)then
            print*,buf(1:indx-1)
            indx=1
          else
            buf(indx:)=' '
            indx=indx+1
          endif
        else
          print*,'>>>>> MOT-CLE NON TROUVE:',term(p)
        endif
      enddo
      if(indx.gt.1)then
        print*,buf(1:indx-1)
      endif
      end
