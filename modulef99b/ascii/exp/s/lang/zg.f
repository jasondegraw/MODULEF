      integer function zg(act,gener,sizgen,mem,rmem,dmem,sizmem)
c     pour generation de code , tableau et pointeur courant
      integer sizmem,sizgen
      integer act,gener(sizgen),mem(sizmem)
      real rmem(sizmem)
      double precision dmem(sizmem/2)
      include 'zgcommon.ins'
c*****************************************************************
      external zgtnam,zgtype
      integer zgtnam
      character*8  zgtype
c*****************************************************************
      save
cccccc  pour recuperer les identificateurs en caracteres  cccc
      character ciden1*80
c     name :tableau des identificateurs
c     nbcara :nombre total de caracteres utilises dans name
      character name(mxcara)*1
c     DESCRIPTION D'UN IDENTIFICATEUR.........................
c     refnam :pointe sur name (debut de l'identificateur)
c     siznam :nombre de caracteres de l'identificateur )
c     typnam :type de l'identificateur(label/typ/proc...) si <0 param formel
c                                                            ==================
c     adrgen = adresse d'implantation de l'identificateur en code genere
c     valid = si typnam=label  adresse du label
c             si typnam=reel   adresse du descripteur dans descri
c             si typnam=double adresse du descripteur dans descri
c             si typnam=entier adresse du descripteur dans descri
c             si typnam=chaine adresse du descripteur dans descri
c             si typnam=proc   adresse du descripteur dans descri
c             si typnam=fentier,...   adresse du descripteur dans descri
c             si typnam=pxx    valeur dans xxvalnam ( cas des parameters)
c     extern = si l'identificateur est external ( apartient a un common)
c     nbname :nombre d'identificateurs memorises
      integer refnam(mxname),siznam(mxname),nbname,nbcara
      integer typnam(mxname),adrgen(mxname)
      integer valid(mxname)
      integer extern(mxname)
c     descripteur de tableau : nb-indices *(borne inf,borne sup)
c     descripteur de proc ou fentier    : nb param
c     ptdesc= pointeur courant dans descri
      integer descri(mxname*5),ptdesc
c     tableaux des valeurs si l'identificateur est un parameter
      integer          ivalnam(mxname)
      real             rvalnam(mxname)
      double precision dvalnam(mxname)
      integer          fncara(mxname)
c     si chaine ivalnam= nombre de caracteres
c     si function ivalnam=adresse de la valeur de la fonction
c                  fncara= nombre de caracteres de la fonction
c     nombre de caracteres declares pour les chaines
      integer nbcarac
c******************************************************************
c           pour help
      character help*77
c     pile des operateurs
      integer oper(mxoper),ptoper
      integer adrval
c     compte des parametres d'une fonction
      integer cparam(mxoper)
c     pile des refs et pointeur sur cette pile (sert pour fonction internes)
      integer ptstk
c     pile des etiquettes des if, et pointeur courant
c     finif = adresse de fin if
c     elseif = adresse des alternatives suivantes
      integer finif(mxval),alors(mxval),ptif
c     debfor = adresse debut instructions du for
c     aduntl = adresse d'implementation du until
c     adstep = adresse d'implementation du step
c     adindx = adresse d'implementation de l'indx
c     adiidx = adresse identificateur index de for
c     adegal = adresse de l'identificateur auquel on affect
c     adaffe = adresse debut affectation  (print)
c     addeb  = adresse debut des instructions (print)
c     adfin  = adresse goto fin des instructions (print)
c     valab  = valeur du label du do
c     ptfor  =pointeur sur piles du for
      integer ptfor,debfor(mxval),adstep(mxval),aduntl(mxval)
     &             ,adindx(mxval),adiidx(mxval)
     +             ,adaffe(mxval),addeb(mxval),adfin(mxval)
     +             ,valab(mxval)
c     refara = pile de ref a un array (indices = tableaux)
c     nbindi = pile du nombre d'indices
c     ptrfar = pointeur sur ces piles
      integer refara(mxval),nbindi(mxval),ptrfar
c     pour savoir si on est en declaration de param formel
      logical paramf
c     pour savoir si on est en definition de parameter
      logical fparameter
c     adparame = adresse de l'identificateur parameter  auquel on affect
      integer adparame
c     pour savoir si param d'appel sont vrais expressions ou des
c          variables simples
      logical vexp
c     indique si l'expression en cours d'evaluation  est une constante
c     si oui les expressions sur constantes sont evalues dans la pile CONST
c       pointer courant dans la pile const
      integer ptcst
c       pile
      double precision const(mxoper)
      integer typcst(mxoper)
c       flag
      logical expcst
c     pour savoir si on est dans la compile d'une proc ou d'une function
      logical inproc
c     pour lister code genere
      logical codgen
      integer ptgen
c     adresse de debut d'interpretation
      integer start
c     pour savoir si l'on est dans un common
      logical fcomon
      integer adoffs
      integer oldetiq
      integer mxdirs
      parameter(mxdirs=8)
      character*80 dir(mxdirs)
      data dir(1)/'include/'/
      data dir(2)/'/udd/f3d/s/include/'/
      data dir(3)/'/udd/saltel/'/
      data dir(4)/'/udd/saltel/tools/s/'/
      data dir(5)/'/udd/saltel/msh3/include/'/
      data dir(6)/'/udd/saltel/bouts/include/'/
      data dir(7)/'/udd/saltel/bouts/lg/include/'/
      data dir(8)/'/udd/saltel/emc2/include/'/
c-------------------------------------------------------------
      integer iad,isize,idx,iadara,ist,i,j,k,l,n,iadpro,iadr
      integer iretur,ii,is,nbcar,adegal,indx
      double precision pi
      character buf*80
      logical ferr,fend
c-------------------------------------------------------------
      integer typden
      integer typdcl ! type de la declaration
c=====================================================================
c     indirection
      character*1 indir
c     nombre d'erreures
      integer nberr
c     nombre de d'objet non declares
      integer nbudef
8888  format(10x,a80)
      zg=vrais
       
      if(act.eq.0)return
      if(act.eq.-1)then
      if(codgen)print*,'[init des actions]'
      ptgen=gener(2)
      adrval=mem(1)
      pi=3.141592653
      ptstk=0
      ptoper=0
      ptbuf=80
      zg=vrais
      codgen=.false.
      listing=.false.
      tracet=0
      nbcar=1
      nbname=0
      nbcara=1
      do i=1,mxname
        siznam(i)=0
        typnam(i)=0
        refnam(i)=0
      enddo
      ptif=0
      ptfor=0
      ptdesc=0
      ptrfar=0
      paramf=.false.
      inproc=.false.
      fparameter=.false.
      typdcl=vide
      ptcst=0
      expcst=.true.
      adegal=0
      adparame=0
      nberr=0
      fcomon=.false.
      adoffs=-3
      start=-1
      return
      endif
      goto(    1,    2,    3,    4,    5,    6,    7,    8,    9,   10
     +    ,   11,   12,   13,   14,   15,   16,   17,   18,   19,   20
     +    ,   21,   22,   23,   24,   25,   26,   27,   28,   29,   30
     +    ,   31,   32,   33,   34,   35,   36,   37,   38,   39,   40
     +    ,   41,   42,   43,   44,   45,   46,   47,   48,   49,   50
     +    ,   51,   52,   53,   54,   55,   56,   57,   58,   59,   60
     +    ,   61,   62,   63,   64,   65,   66,   67,   68,   69,   70
     +    ,   71,   72,   73,   74,   75,   76,   77,   78,   79,   80
     +    ,   81,   82,   83,   84,   85,   86,   87,   88,   89,   90
     +    ,   91,   92,   93,   94,   95,   96,   97,   98,   99,  100
     +    ,  101,  102,  103,  104,  105,  106,  107,  108,  109,  110
     +    ,  111,  112,  113,  114,  115,  116,  117,  118,  119,  120
     +    ,  121,  122,  123,  124,  125,  126,  127,  128,  129,  130
     +            ),act -    0
        print*,'action inconnue!...',act
        call tilt
      
    1 continue
c     [init_compilation]
      if(codgen)print*,'[init_compilation]'
      call zgpshc(1.d00,entier,gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,vrais)
      return
    2 continue
c     [errprog]
      print*,'######### erreur: program faux'
      nberr=nberr+1
      goto 9998
      return
    3 continue
c     [raz_ids]
      if(codgen)print*,'[raz_id]'
      nbudef=0
c     detruit touts les identificateurs sauf ceux de type procedure et ceux extern
c          et verifie qu'ils ont ete declares, elle tasse tout
      if(nbname.le.0)then
        mem(1)=adrval
        gener(2)=ptgen
        return
      endif
      if(listing)call zglist(nbname,name,refnam,siznam,typnam,adrgen
     +    ,extern
     +    ,valid,descri,mem,rmem,dmem,sizmem,ivalnam,rvalnam,dvalnam
     +    ,gener,sizgen,fncara)
      isize=1
      ii=0
      i=1
c     raz des descripteurs
      ptdesc=0
7001  continue
      if(i.le.nbname)then
        if(abs(typnam(i)).ne.proc
     +  .and.abs(typnam(i)).ne.fentier
     +  .and.abs(typnam(i)).ne.freel
     +  .and.abs(typnam(i)).ne.fbool
     +  .and.abs(typnam(i)).ne.fdouble
     +  .and.abs(typnam(i)).ne.fchaine
     +  .and.extern(i).eq.0
     +  )then
c         case de libre  i
          if(abs(typnam(i)).eq.label)then
            if(adrgen(i).eq.vide)then
              print*,'###erreur: label non declare:',
     &        (name(refnam(i)+k-1),k=1,siznam(i))
              nbudef=nbudef+1
            endif
          endif
c          print*,i,' detruit:"',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
c         on essai de recupere cettte case
          j=i+1
7002      continue
          if(j.le.nbname)then
            if(abs(typnam(j)).eq.proc
     +      .or.abs(typnam(j)).eq.fentier
     +      .or.abs(typnam(j)).eq.freel
     +      .or.abs(typnam(j)).eq.fbool
     +      .or.abs(typnam(j)).eq.fdouble
     +      .or.abs(typnam(j)).eq.fchaine
     +      .or.extern(j).gt.0
     +      )then
c             j doit etre garde. On recopie j dans i
              typnam(i)=typnam(j)
c             on ne garde que le nombre de param
              ptdesc=ptdesc+1
              descri(ptdesc)=descri(valid(j))
              valid(i)=ptdesc
c             teste si j est une variable externe
              if(abs(typnam(j)).ne.proc
     +        .and.abs(typnam(j)).ne.fentier
     +        .and.abs(typnam(j)).ne.freel
     +        .and.abs(typnam(j)).ne.fbool
     +        .and.abs(typnam(j)).ne.fdouble
     +        .and.abs(typnam(j)).ne.fchaine
     +        .and.extern(j).ne.0
     +        )then
                n=descri(valid(j))
                do k=1,n
                  ptdesc=ptdesc+1
                  descri(valid(i)+k)=descri(valid(j)+k)
                enddo
              else
                ptdesc=ptdesc+1
                descri(ptdesc)=0
              endif
              adrgen(i)=adrgen(j)
              siznam(i)=siznam(j)
              refnam(i)=refnam(j)
              ivalnam(i)=ivalnam(j)
              fncara(i)=fncara(j)
              extern(i)=2
              if(refnam(i).gt.isize)then
c               tasse name
                do  k=1,siznam(i)
                  name(isize+k-1)=name(refnam(i)+k-1)
                enddo
                refnam(i)=isize
              endif
              isize=isize+siznam(i)
c              print*,i,' copie"',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
c     +          ,' valid=',valid(i)
c              print*,' son nombre de parametres est:',descri(valid(i))
c             detruite la case j
              typnam(j)=vide
              siznam(j)=0
              extern(j)=0
c             derniere case recopiee
              ii=i
              i=i+1
              goto 7001
            endif
            j=j+1
            goto 7002
          endif
        else
c         case occupee par proc ou function ou external  on la garde
          if(refnam(i).gt.isize)then
c           tasse name
            do k=1,siznam(i)
              name(isize+k-1)=name(refnam(i)+k-1)
            enddo
            refnam(i)=isize
          endif
          isize=isize+siznam(i)
c         derniere case recopiee
          ii=i
          if(adrgen(i).le.vide.and.listing)then
            print*,'#####ATTENTION: PROCEDURE NON DEFINIE:',
     &      (name(refnam(i)+j-1),j=1,siznam(i))
     +      ,' adrgen=',adrgen(i)
            j=adrgen(i)
1000        continue
            if(j.lt.vide)then
              print*,'     apellee en:',j
              j=gener(abs(j))
              goto 1000
            endif
            nbudef=nbudef+1
          endif
c         on ne garde que le nombre de param
          ptdesc=ptdesc+1
          descri(ptdesc)=descri(valid(i))
          j=valid(i)
          n=descri(valid(i))
          valid(i)=ptdesc
c         teste si i est une variable externe
          if(abs(typnam(i)).ne.proc
     +    .and.abs(typnam(i)).ne.fentier
     +    .and.abs(typnam(i)).ne.freel
     +    .and.abs(typnam(i)).ne.fbool
     +    .and.abs(typnam(i)).ne.fdouble
     +    .and.abs(typnam(i)).ne.fchaine
     +    .and.extern(i).ne.0
     +    )then
c            print*,'    "',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
c     +            ,'  n=',n,' valid(i)=',valid(i),' j=',j
            do k=1,n
              ptdesc=ptdesc+1
              descri(valid(i)+k)=descri(j+k)
            enddo
          else
            ptdesc=ptdesc+1
            descri(ptdesc)=0
          endif
c          print*,i,' garde:"',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
c     +          ,' valid=',valid(i)
        endif
        i=i+1
        goto 7001
      endif
      nbname=ii
      nbcara=isize
c      print*,'nbname=',nbname,' nbcara=',nbcara
      return
    4 continue
c     [end]
      if(codgen)print*,ptgen,' : ','[end] nuetiq= ',nuetiq
      call zggen1(stop,gener,sizgen,ptgen,codgen,entier,' ')
      if(nuetiq.gt.consol)then
        print*,'attention: end dans un include; imbrication='
     &                       ,nuetiq-20+1
        print*,'adresse de depart:',gener(1)
      endif
      if(gener(1).eq.0)then
        print*,'ATTENTION: PAS ENCORE D''ADRESSE DE DEPART'
        print*,'Code non executable.....'
      endif
      print*,'FIN DE LA COMPILATION!....'
      if(adrval.ge.sizmem-1)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        nberr=nberr+1
        adrval=sizmem+1
      endif
      if(nberr.ne.0)then
        print*,'NOMBRE D''ERREUR(S):',nberr
      endif
      if(nbudef.ne.0)then
        print*,'NOMBRE D''OBJET(S) NON DECLARE(S):',nbudef
      endif
      if(nbudef.ne.0.or.nberr.ne.0)then
        print*,'CODE NON EXECUTABLE'
        gener(1)=-abs(gener(1))
      endif
      mem(1)=adrval
      gener(2)=ptgen
      print*,'taille du code genere:',gener(2)
      print*,'taille memoire necessaire pour execution:',mem(1)
      print*,'adresse de depart:',gener(1)
      if(tracet.eq.99)then
        close (tracet)
      endif
      if(ptif.ne.0)then
        print*,'ERREUR: END DANS UN "IF" NON FERME',ptif
        nberr=nberr+1
      endif
      if(ptfor.ne.0)then
        print*,'ERREUR: END DANS UN "FOR" NON FERME',ptfor
        nberr=nberr+1
      endif
      if(codgen)then
        print*,'.................... impression du code genere.........'
        mem(1)=adrval
        gener(2)=ptgen
        call zgdbug(gener,sizgen,mem,rmem,dmem,sizmem)
      endif
      return
    5 continue
c     [stop]
      call zggen1(stop,gener,sizgen,ptgen,codgen,entier,' ')
      return
    6 continue
c     [proc]
      typdcl=vide
      return
    7 continue
c     [in_proc]
      ptoper=ptoper+1
      if(typdcl.eq.entier)then
        oper(ptoper)=fentier
      elseif(typdcl.eq.reel)then
        oper(ptoper)=freel
      elseif(typdcl.eq.bool)then
        oper(ptoper)=fbool
      elseif(typdcl.eq.double)then
        oper(ptoper)=fdouble
      elseif(typdcl.eq.chaine)then
        oper(ptoper)=fchaine
      else
        oper(ptoper)=proc
      endif
      cparam(ptoper)=0
c     les declarations suivantes sont celles des param formels
      paramf=.true.
      inproc=.true.
c     adresse de retour
      call zgpshc(1.d00,entier,gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,vrais)
      return
    8 continue
c     <test_id>
      zg=
     +  zgtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
c      if(zg.eq.vrais)then
c        print*,'   predicat <test_id> ',ident(1:sizden), ' existe'
c      else
c        print*,'   predicat <test_id> ',ident(1:sizden),' n''existe pas'
c      endif
      return
    9 continue
c     [resoudre_proc]
      if(codgen)print*,'[resoudre_proc]   iadr=',iadr
      iadpro=iadr
      j=adrgen(iadpro)
      adrgen(iadpro)=ptgen+1
7200  continue
      if(j.lt.vide)then
        if(codgen)
     +  print*,'   on resout le call en:  j=',j,' par',adrgen(iadpro)
        k=gener(abs(j))
        gener(abs(j))=adrgen(iadpro)
        j=k
        goto 7200
      endif
      ptdesc=ptdesc+1
      descri(ptdesc)=0
      valid(iadpro)=ptdesc
c     pour pointeur sur descri sur adresse param formel
      ptdesc=ptdesc+1
      descri(ptdesc)=vide
      return
   10 continue
c     [dcl_funct]
      if(typdcl.eq.entier)then
        typden=fentier
      elseif(typdcl.eq.reel)then
        typden=freel
      elseif(typdcl.eq.bool)then
        typden=fbool
      elseif(typdcl.eq.double)then
        typden=fdouble
      elseif(typdcl.eq.chaine)then
        typden=fchaine
      elseif(typdcl.eq.vide)then
        typden=proc
      else
        print*,'DCL_FUNCT:TYPE INCONNU POUR CETTE FONCTION',typdcl
      endif
      typdcl=typden
      if(codgen)print*,'[dcl_funct]',typdcl,typden
      call zgdcl(ident,sizden,typden,typnam,name,refnam,
     & siznam,nbname,nbcara,iadr,valid,adrgen)
      iadpro=iadr
      adrgen(iadpro)=ptgen+1
      ptdesc=ptdesc+1
      descri(ptdesc)=0
      valid(iadpro)=ptdesc
c     pour pointeur sur descri sur adresse param formel
      ptdesc=ptdesc+1
      descri(ptdesc)=vide
c     adresse memoire de la valeur de la function
c     si function ivalnam=adresse de la valeur de la fonction
      adrval=adrval+1
      if(adrval.ge.sizmem-3)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        return
      endif
      if(typden.eq.fdouble)then
        if(mod(adrval+1,2).eq.0)then
          adrval=adrval+1
        endif
      endif
      ivalnam(iadpro)=adrval
      if(codgen)print*,'      dcl_funct: adresse de la valeur',adrval
      if(typden.eq.fdouble)then
        adrval=adrval+1
      elseif(typden.eq.fchaine)then
        if(codgen)print*,' Fonction carac nombre de caracteres:',nbcarac
        fncara(iadpro)=nbcarac
        mem(adrval)=nbcarac
        do i=1,nbcarac
           mem(adrval+i)=ichar(' ')
        enddo
        adrval=adrval+nbcarac
      endif
      return
   11 continue
c     [retour]
c     adresse de l'adresse de retour
      adrval=adrval+1
      if(adrval.ge.sizmem-1)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        nberr=nberr+1
        return
      endif
      iretur=adrval
      if(ptgen.ge.sizgen-1)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
      endif
      ptgen=ptgen+1
      gener(ptgen)=adrval
      if(codgen)print*,ptgen,' --> adresse de l''adresse de retour'
     +            ,gener(ptgen)
      return
   12 continue
c     [deb_proc]
      if(codgen)print*,'[deb_proc] on a ',cparam(ptoper),' parametres'
      descri(valid(iadpro))=cparam(ptoper)
c     les declarations suivantes seront normales
      paramf=.false.
      call zggen2(debpro,cparam(ptoper),gener,sizgen,ptgen,codgen,proc
     +                     ,' ')
c     a la suite de debpro et du nombre de parametres, liste des adresses des param formel
      n=descri(valid(iadpro))
      l=descri(valid(iadpro)+1)
      if(ptgen.ge.sizgen-n-1)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
      endif
      do i=1,n
         gener(ptgen+n-i+1)=descri(l)
         if(codgen)print*,ptgen+n-i+1,'  -->',gener(ptgen+n-i+1)
         l=descri(l+1)
      enddo
      ptgen=ptgen+n
      typdcl=vide
      return
   13 continue
c     [return]
      if(codgen)print*,ptgen,' : ','[return]'
      if(typnam(iadpro).ne.proc)then
c       pour les functions on empile leur valeur
        if(codgen)print*,' empile la valeur en',ivalnam(iadpro)
        if(abs(typnam(iadpro)).eq.chaine
     + .or.abs(typnam(iadpro)).eq.fchaine)then
          if(codgen)print*,' Fonction character on met ses bornes'
          call zgpshc(1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zgpshc(dble(fncara(iadpro)),entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zggen1(substr,gener,sizgen,ptgen,codgen,fchaine,' ')
        endif
        call zggen2(pushid,ivalnam(iadpro),gener,sizgen,ptgen,codgen
     +         ,typnam(iadpro),' ')
      endif
      call zggen2(goto,iretur,gener,sizgen,ptgen,codgen,adress,'*')
      return
   14 continue
c     [out_proc]
      ptoper=ptoper-1
      inproc=.false.
      return
   15 continue
c     [err_id_deja_dcl]
      print*,'######## warning identificateur deja declare'
      goto 9998
9998  continue
      print*,'typval=',typval
      if(sizden.gt.0.and.sizden.lt.255)then
        print*,'        identificateur:''',ident(1:sizden),''''
      endif
      do i=1,80
        buf(i:i)=' '
      enddo
      buf(ptbuf:ptbuf)='!'
      write(*,8888)buf
      listing=.true.
      return
   16 continue
c     [dcl_id]
      typden=typdcl
      if(typden.eq.vide)then
        typden=reel
        if( lge(ident(1:1),'i').and.lle(ident(1:1),'n')
     +  )then
           typden=entier
        endif
      endif
      if(paramf)then
         typden=-typden
      endif
      if(codgen)print *,'[dcl_id]  typden=',typden,' typdcl=',typdcl
      call zgdcl(ident,sizden,typden,typnam,name,refnam,
     & siznam,nbname,nbcara,iadr,valid,adrgen)
      iadara=iadr
      ptdesc=ptdesc+1
      descri(ptdesc)=0
      valid(iadara)=ptdesc
      if(typnam(iadr).eq.chaine)then
        ivalnam(iadr)=nbcarac
      endif
      if(fcomon)then
        if(extern(iadr).eq.0)then
          extern(iadr)=1
        endif
      endif
      return
   17 continue
c     [fin_dcl_id]
      if(codgen)then
        print*,' iadara=',iadara,' typnam=',typnam(iadara)
      endif
      if(typnam(iadara).lt.0)then
c       cas des parametres formels:
c       verification si pas deja declare
        if(adrgen(iadara).ne.vide)then
          if(codgen)
     +     print*,'[fin_dcl_id] formel deja declare "'
     +       ,(name(refnam(iadara)+i-1),i=1,siznam(iadara)),'"'
     +     ,' en',adrgen(iadara)
     +     ,' typ=',typnam(iadara)
        else
c         adresse de l'adresse de la variable
          adrval=adrval+1
          if(adrval.ge.sizmem-1)then
            print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
            nberr=nberr+1
            return
          endif
          adrgen(iadara)=adrval
c         on sauve l'adresse de ce param formel dans les param de la proc
          ptdesc=ptdesc+1
          descri(valid(iadpro))=descri(valid(iadpro))+1
          descri(ptdesc+1)=descri(valid(iadpro)+1)
          descri(valid(iadpro)+1)=ptdesc
          descri(ptdesc)=adrval
          ptdesc=ptdesc+1
          if(codgen)print*,'[fin_dcl_id] formel "'
     +       ,(name(refnam(iadara)+i-1),i=1,siznam(iadara)),'"'
     +       ,' adresse ',adrval
     +       ,' typ=',typnam(iadara)
        endif
        do i=1,descri(valid(iadara)),2
          if(codgen)
     +     print*,i,'      ',' adresse du min:',descri(valid(iadara)+i)
     +                     ,' adresse du max ',descri(valid(iadara)+i+1)
        enddo
      else
        is=1
c       calcul de la taille du tableau
        do i=1,descri(valid(iadara)),2
          k=descri(valid(iadara)+i+1)-descri(valid(iadara)+i)+1
          is=is*k
        enddo
        if(adrval.ge.sizmem-1)then
          print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
          nberr=nberr+1
          return
        endif
        if(typnam(iadara).eq.double)then
          if(mod(adrval+1,2).eq.0)then
            adrval=adrval+1
          endif
          is=is*2
        elseif(typnam(iadara).eq.chaine)then
          is=is*ivalnam(iadara)  +1
        elseif(typnam(iadara).eq.fchaine)then
          is=is*fncara(iadara)  +1
        endif
        if(extern(iadara).le.1)then
          if(extern(iadara).eq.1)then
            extern(iadara)=2
          endif
          if(adrval.ge.sizmem-is-2)then
            print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
            nberr=nberr+1
            return
          endif
          adrgen(iadara)=adrval+1
          if(typnam(iadara).eq.chaine.or.typnam(iadara).eq.fchaine)then
            if(codgen)then
              print*,'on met la taille de la chaine en memoire'
              print*,'nbcarac=',nbcarac,' iadara=',iadara,' adrgen()='
     +          ,adrgen(iadara)
            endif
            mem(adrgen(iadara))=nbcarac    ! on met la taille en memoire
            do i=adrgen(iadara)+1,adrval
              mem(i)=ichar(' ') ! on met des blancs dans la chaine
            enddo
          endif
          adrval=adrval+is
        endif
        if(codgen)
     + print*,'[fin_dcl_id]  "'
     + ,(name(refnam(iadara)+i-1),i=1,siznam(iadara)),'"'
     + ,' array de ',is,' elements entre: ',adrgen(iadara),' et ',adrval
     + ,' nb indices',descri(valid(iadara)),' / 2'
     + ,' typ=',typnam(iadara)
        do i=1,descri(valid(iadara)),2
          if(codgen)
     +     print*,i,'      ',' min:',descri(valid(iadara)+i)
     +                      ,' max ',descri(valid(iadara)+i+1)
        enddo
      endif
      return
   18 continue
c     [addparam]
      if(codgen)print*,'[addparam]',cparam(ptoper)
      cparam(ptoper)=cparam(ptoper)+1
      return
   19 continue
c     [dcl_vide]
      if(codgen)print*,'[dcl_vide]'
      typdcl=vide
      return
   20 continue
c     [end_for]
12345 continue
      if(codgen)print*,ptgen,' : ','[end_for]',' en ',ptgen+1
c        gener  indx=indx+step
      if(ptfor.le.0)then
        print*,'ERREUR: ENDDO D''UNE BOUCLE NON COMMENCEE'
        nberr=nberr+1
        return
      endif
      indir=' '
      if(typnam(adiidx(ptfor)).lt.0)then
        indir='*'
      endif
      call zggen2(pushad,adindx(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir)
      call zggen2(pushid,adindx(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir)
      call zggen2(pushid,adstep(ptfor),gener,sizgen,ptgen,codgen
     +         ,typnam(adiidx(ptfor)),' ')
      call zggen1(add2,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +          ,' ')
      call zgconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen)
      call zggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +           ,' ')
c     gener goto debfor
      call zggen2(goto,debfor(ptfor),gener,sizgen,ptgen,codgen,adress
     +          ,' ')
c     resoudre ref au fin_for
      if(codgen)then
        print*,'   end_for: en ',debfor(ptfor)+7,' on met: ',ptgen+1
      endif
      gener(debfor(ptfor)+7)=ptgen+1
      ptfor=ptfor-1
      return
   21 continue
c     [flip_flop_code_generer]
      codgen=.not.codgen
      return
   22 continue
c     [flip_flop_listing]
      listing=.not.listing
      return
   23 continue
c     [ref_avant_proc]
      if(codgen)print*,'[ref_avant_proc]'
      typden=proc
      call zgdcl(ident,sizden,typden,typnam,name,refnam,
     & siznam,nbname,nbcara,iadr,valid,adrgen)
      iadpro=iadr
      adrgen(iadpro)=vide
      ptoper=ptoper+1
      oper(ptoper)=iadpro
      cparam(ptoper)=0
      ptdesc=ptdesc+1
      descri(ptdesc)=0
      valid(iadpro)=ptdesc
c     pour pointeur sur descri sur adresse param formel
      ptdesc=ptdesc+1
      descri(ptdesc)=vide
      return
   24 continue
c     [external]
c     pour dire que le nombre de parametres est inconnu
      descri(valid(iadpro))=-1
c     adresse memoire de la valeur de la function
c     si function ivalnam=adresse de la valeur de la fonction
      adrval=adrval+1
      if(adrval.ge.sizmem-3)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        return
      endif
      if(typnam(iadpro).eq.fdouble)then
        if(mod(adrval+1,2).eq.0)then
          adrval=adrval+1
        endif
      endif
      ivalnam(iadpro)=adrval
      if(codgen)print*,'      external: adresse de la valeur',adrval
      if(typnam(iadpro).eq.fdouble)then
        adrval=adrval+1
      endif
      return
   25 continue
c     [adr_data]
      adegal=iadr
      indx=0
      return
   26 continue
c     [data_num]
      if(typnam(adegal).eq.entier)then
        mem(adrgen(adegal)+indx)=rval
      elseif(typnam(adegal).eq.reel)then
        rmem(adrgen(adegal)+indx)=rval
      elseif(typnam(adegal).eq.double)then
        dmem((adrgen(adegal)+indx)/2+1)=rval
      elseif(typnam(adegal).eq.bool)then
        mem(adrgen(adegal)+indx)=rval
      else
        print*,'ERREUR type inconnu dans data',typnam(adegal)
        nberr=nberr+1
      endif
      indx=indx+1
      return
   27 continue
c     [data_numn]
      if(typnam(adegal).eq.entier)then
        mem(adrgen(adegal)+indx)=-rval
      elseif(typnam(adegal).eq.reel)then
        rmem(adrgen(adegal)+indx)=-rval
      elseif(typnam(adegal).eq.double)then
        dmem((adrgen(adegal)+indx)/2+1)=-rval
      elseif(typnam(adegal).eq.bool)then
        mem(adrgen(adegal)+indx)=-rval
      else
        print*,'ERREUR type inconnu dans data negative',typnam(adegal)
        nberr=nberr+1
      endif
      indx=indx+1
      return
   28 continue
c     [data_string]
      k=mem(adrgen(adegal))
      do i=1,min(sizden,k)
        mem(adrgen(adegal)+indx*k +i)=ichar(ident(i:i))
        if(codgen)then
           print*,'    data string=',adrgen(adegal)+i+indx*k
     +       ,' : carac="',char(mem(adrgen(adegal)+i+indx*k)),'"'
        endif
      enddo
      indx=indx+1
      return
   29 continue
c     <if_parameter>
      if(    typnam(iadr).eq.pentier
     +   .or.typnam(iadr).eq.preel
     +   .or.typnam(iadr).eq.pdouble
     +   .or.typnam(iadr).eq.pbool)then
        zg=vrais
      else
        zg=faux
      endif
      return
   30 continue
c     [val_parameter]
      if(codgen)print*,'[val_parameter]',typnam(iadr)
      if(typnam(iadr).eq.pentier)then
        typval=entier
        rval=ivalnam(iadr)
      elseif(typnam(iadr).eq.preel)then
        typval=double
        rval =rvalnam(iadr)
      elseif(typnam(iadr).eq.pdouble)then
        typval=double
        rval=dvalnam(iadr)
      elseif(typnam(iadr).eq.pbool)then
        typval=entier
        rval=ivalnam(iadr)
      endif
      return
   31 continue
c     [run]
       print*,'run: taille du code genere:',ptgen
       print*,'run: taille memoire necessaire pour execution:',adrval
       print*,'run: Adresse premiere instruction:',gener(1)
      if((nuetiq.eq.consol.or.nuetiq.le.0)
     +.and.ptif.eq.0.and.ptfor.eq.0.and..not.inproc
     + .and.nberr.eq.0.and.nbudef.eq.0.and.adrval.lt.sizmem-1)then
        mem(1)=adrval
        gener(2)=ptgen
        call zgrun(gener,sizgen,mem,rmem,dmem,sizmem,start)
      else
        if(nuetiq.eq.consol.or.nuetiq.le.0)then
          n=1
        else
          n=20-nuetiq+1
        endif
        print*,'attention: run dans un ''include'' : imbrication=',n
        print*,' ou  dans un ''if'' ou dans un ''for'' '
        if(adrval.ge.sizmem-1)then
          print*,'ou plus de place memoire!....'
          nberr=nberr+1
        endif
        if(nberr.ne.0)then
          print*,'ou nombre d''erreur(s):',nberr
        endif
        if(nbudef.ne.0)then
          print*,'ou nombre d''objet(s) non declare(s):',nbudef
        endif
        print*,' on ne fait rien'
      endif
      return
   32 continue
c     [nam_proc]
      iadpro=iadr
      ptoper=ptoper+1
      oper(ptoper)=iadpro
      cparam(ptoper)=0
      return
   33 continue
c     [call]
      iadpro=oper(ptoper)
      if(codgen)print*,'[call] nbparam=',cparam(ptoper),' adresse='
     &                 ,adrgen(iadpro)
      if(codgen)print*,'nombre para declares:'
     &                ,descri(valid(iadpro))
c     empile nombre de param effectifs (nombre entier)
      call zgpshc(dble(cparam(ptoper)),entier,gener,sizgen,ptgen
     +    ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      if(adrgen(iadpro).gt.vide)then
        call zggen2(call,adrgen(iadpro),gener,sizgen,ptgen,codgen,adress
     +              ,' ')
        if(descri(valid(iadpro)).ge.0)then
          if(descri(valid(iadpro)).ne.cparam(ptoper))then
             print*,'#########ERREUR DE NOMBRE DE PARAMETRES'
             print*,'NOMBRE DE PARAMETRES EFFECTIFS=',cparam(ptoper)
     +           ,' DIFFERENT'
             print*,'DU NOMBRE DE PARAMETRES DECLARES='
     +           ,descri(valid(iadpro))
            nberr=nberr+1
          endif
        else
          descri(valid(iadpro))=cparam(ptoper)
          adrgen(iadpro)=-ptgen
        endif
      else
c       call sur proc non encore definie, on chaine les call en negatif
        call zggen2(call,adrgen(iadpro),gener,sizgen,ptgen,codgen,adress
     +              ,' ')
        adrgen(iadpro)=-ptgen
      endif
      ptoper=ptoper-1
      return
   34 continue
c     [init_fortran]
      ptoper=ptoper+1
      oper(ptoper)=ftn
      cparam(ptoper)=0
      return
   35 continue
c     [fortran]
      iadpro=oper(ptoper)
      if(codgen)print*,'[fortran] nbparam=',cparam(ptoper)
c     empile nombre de param effectifs (nombre entier)
      call zgpshc(dble(cparam(ptoper)),entier,gener,sizgen,ptgen
     +     ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      call zggen1(ftn,gener,sizgen,ptgen,codgen,entier,' ')
      ptoper=ptoper-1
      return
   36 continue
c     [fausse_exp]
      vexp=.false.
      return
   37 continue
c     [string]
c     adresse de la string
      iad=adrval+1
      adrval=adrval+1
      if(adrval.ge.sizmem-1-sizden-1)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        nberr=nberr+1
        return
      endif
      mem(adrval)=sizden
      ptcst=ptcst+1
      if(expcst)then
        const(ptcst)=adrval
      endif
      typcst(ptcst)=chaine
      do i=1,sizden
        adrval=adrval+1
        mem(adrval)=ichar(ident(i:i))
        if(codgen)print*,'    mem=',adrval,' : carac='''
     +                  ,char(mem(adrval)),''''
      enddo
c     extrema de la string
cx      call zgpshc(1.d00,entier,gener,sizgen,ptgen
cx     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
cx      call zgpshc(dble(sizden),entier,gener,sizgen,ptgen
cx     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      call zgpshc(0.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      call zgpshc(-1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      call zggen1(substr,gener,sizgen,ptgen,codgen,chaine,' ')
c     on empile la string (son adresse)
      call zggen2(pushad,iad,gener,sizgen,ptgen,codgen,chaine,' ')
      if(codgen)print*,ptgen,' : nombre de caracteres=',mem(iad)
      return
   38 continue
c     [exp_non_const]
      if(expcst)then
        if(fparameter)then
          if(codgen)print*,ptcst,' // valeur du parameter ='
     +                    ,const(ptcst),' pour',adparame
          if(typnam(adparame).eq.pentier)then
            ivalnam(adparame)=const(ptcst)
          elseif(typnam(adparame).eq.preel)then
            rvalnam(adparame)=const(ptcst)
          elseif(typnam(adparame).eq.pdouble)then
            dvalnam(adparame)=const(ptcst)
          elseif(typnam(adparame).eq.pbool)then
            ivalnam(adparame)=const(ptcst)
          else
            print*,'ERREUR exp_non_const type parameter inconnu'
     +            ,typnam(adparame),adparame
            nberr=nberr+1
          endif
          mem(1)=adrval
          gener(2)=ptgen
          return
        endif
        if(codgen)print*,ptcst,' // ','[exp_non_const] ',ptcst,ptgen
        if(ptcst.gt.0)then
          do i=1,ptcst
            call zgpshc(const(i),typcst(i),gener,sizgen,ptgen
     +      ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          enddo
        endif
        expcst=.false.
      endif
      return
   39 continue
c     [type_exp]
      if(vexp)then
c       c'est une expression vrais, on cree une dummy, on y met
c       sa valeur, et on passe son adresse
        adrval=adrval+1
        if(adrval.ge.sizmem-3)then
          print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
          return
        endif
        if(typcst(ptcst).eq.double)then
          if(mod(adrval+1,2).eq.0)then
            adrval=adrval+1
          endif
        endif
        call zggen2(ranger,adrval,gener,sizgen,ptgen,codgen
     +             ,typcst(ptcst),' ')
        call zggen2(pushad,adrval,gener,sizgen,ptgen,codgen
     +              ,typcst(ptcst),' ')
        if(typcst(ptcst).eq.double)then
          adrval=adrval+1
        endif
      else
c       c'est juste un nom, on passe son adresse et non sa valeur
        if(mod(abs(gener(ptgen-1)),1000).eq.pushid)then
          i=(abs(gener(ptgen-1))-pushid)/1000
          gener(ptgen-1)=pushad+1000*abs(i)
          if(codgen)print*,ptgen-1,'--> PUSH_ADRESSE EN PLACE DU PUSHID'
     +           ,' type=',i
        elseif(mod(abs(gener(ptgen-1)),1000).eq.pushta)then
          i=(abs(gener(ptgen-1))-pushta)/1000
          gener(ptgen-1)=pushat+1000*abs(i)
          if(codgen)print*,ptgen-1
     +          ,' --> PUSH_ADRESSE_TABLEAU EN PLACE DU PUSH_TABLEAU'
     +          ,' type=',i
        endif
      endif
      return
   40 continue
c     [debut]
      if(gener(1).eq.0.and. .not. inproc)then
         gener(1)=ptgen+1
         start=gener(1)
      endif
c      print*,'nouveau debut de execution=',gener(1),' inproc=',inproc
      return
   41 continue
c     [in_common]
      fcomon=.true.
      typdcl=vide
      return
   42 continue
c     [out_common]
      fcomon=.false.
      return
   43 continue
c     [dcl_real]
      if(codgen)print*,'[dcl_real]'
      typdcl=reel
      return
   44 continue
c     [dcl_intg]
      if(codgen)print*,'[dcl_entier]'
      typdcl=entier
      return
   45 continue
c     [dcl_char]
      if(codgen)print*,'[dcl_chaine]'
      typdcl=chaine
      nbcarac=0
      return
   46 continue
c     [nbcarac]
      nbcarac=rval
      return
   47 continue
c     [dcl_double]
      if(codgen)print*,'[dcl_double]'
      typdcl=double
      return
   48 continue
c     [dclsp]
      if(typdcl.eq.reel.and.rval.eq.8.d00)then
        typdcl=double
      elseif(typdcl.eq.reel.and.rval.eq.4.d00)then
      else
        print*,'######## warning: declaration speciale non interpretee'
      endif
      return
   49 continue
c     [re_dcl_id]
      if(codgen)print*,'[re_dcl_id]   typdcl=',typdcl,iadr,typnam(iadr)
c     cas de redeclaration ( on donne le type des parametres formels )
      typden=typdcl
      iadara=iadr
      if(typnam(iadr).lt.0)then
c       on change le type d'un param formel
        typnam(iadr)=-abs(typden)
      elseif(typnam(iadr).eq.proc
     +  .or.typnam(iadr).eq.fentier
     +  .or.typnam(iadr).eq.freel
     +  .or.typnam(iadr).eq.fdouble
     +  .or.typnam(iadr).eq.fbool
     +  .or.typnam(iadr).eq.fchaine
     +)then
c       external function
        if(abs(typden).eq.entier)then
          typnam(iadr)=fentier
        elseif(abs(typden).eq.reel)then
          typnam(iadr)=freel
        elseif(abs(typden).eq.double)then
          typnam(iadr)=fdouble
        elseif(abs(typden).eq.chaine)then
          typnam(iadr)=fchaine
          fncara(iadr)=nbcarac
          ivalnam(iadr)=adrval
          if(codgen)then
            print*,'  fchaine nbcara=',fncara(iadr),' adresse resultat='
     +          ,ivalnam(iadr)
          endif
          mem(ivalnam(iadr))=fncara(iadr)
          do i=1,fncara(iadr)
            mem(ivalnam(iadr)+i)=ichar(' ')
          enddo
          adrval=adrval+fncara(iadr)
        elseif(abs(typden).eq.fbool)then
          typnam(iadr)=fbool
        endif
      else
c       double declaration?
        if(extern(iadr).eq.0)then
          print*,'######## warning identificateur deja declare'
          goto 9998
        endif
        if(typdcl.gt.0)typnam(iadr)=typdcl
      endif
      return
   50 continue
c     <if_funct>
      if(typnam(iadr).eq.proc)then
          i=refnam(iadr)
          typnam(iadr)=freel
          if( lge(name(i),'i').and.lle(name(i),'n'))then
             typnam(iadr)=fentier
          endif
c         adresse memoire de la valeur de la function
c         si function ivalnam=adresse de la valeur de la fonction
          adrval=adrval+1
          if(adrval.ge.sizmem-3)then
            print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
            nberr=nberr+1
            return
          endif
          if(typnam(iadr).eq.fdouble)then
            if(mod(adrval+1,2).eq.0)then
              adrval=adrval+1
            endif
          endif
          ivalnam(iadr)=adrval
          if(codgen)print*,'      <if_func> adresse de la valeur',adrval
          if(typnam(iadr).eq.fdouble)then
            adrval=adrval+1
          endif
          print*,'<if_funct>: change le type d''un external'
          print*,'   "',(name(i+j-1),j=1,siznam(iadr))
      endif
      if(    typnam(iadr).eq.fentier
     +   .or.typnam(iadr).eq.freel
     +   .or.typnam(iadr).eq.fdouble
     +   .or.typnam(iadr).eq.fbool
     +   .or.typnam(iadr).eq.fchaine
     +)then
        zg=vrais
      else
        zg=faux
      endif
      return
   51 continue
c     [re_dcl_chaine]
        ivalnam(iadr)=rval
      return
   52 continue
c     [borne]
      if(codgen)print*,'[borne]  =',extern(iadara)
      if(typnam(iadara).lt.0)then
c       borne formelle
        if(descri(valid(iadara)).eq.0)then
c         on realloue un descripteur
          ptdesc=ptdesc+1
          valid(iadara)=ptdesc
          descri(ptdesc)=0
        endif
        descri(valid(iadara))=descri(valid(iadara))+1
        if(expcst)then
          if(ptcst.gt.0)then
            do i=1,ptcst
              call zgpshc(const(i),typcst(i),gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
            enddo
          endif
          expcst=.false.
        endif
c       adresse de la valeur de la borne
        adrval=adrval+1
        if(adrval.ge.sizmem-1)then
          print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
          nberr=nberr+1
          return
        endif
        ptdesc=ptdesc+1
        descri(ptdesc)=adrval
c       gener le code pour mettre la valeur de la borne dans adrval et
c       garder l'adresse en pile
        if(codgen)print*,'[borne] formelle en adrval'
        call zggen2(ranger,adrval,gener,sizgen,ptgen,codgen,entier,' ')
      else
c       borne reel
        if(extern(iadara).le.1)then
          descri(valid(iadara))=descri(valid(iadara))+1
          if(expcst)then
            ptdesc=ptdesc+1
c           valeur de la borne
            descri(ptdesc)=const(ptcst)
            expcst=.false.
          else
            print*,'####### erreur on attendait un nombre pour la borne'
            nberr=nberr+1
            goto 9998
          endif
        endif
      endif
      return
   53 continue
c     [borne1]
      if(codgen)print*,'[borne1] ',extern(iadara)
      if(typnam(iadara).lt.0)then
c       borne formelle = 1
        if(descri(valid(iadara)).eq.0)then
c         on realloue un descripteur
          ptdesc=ptdesc+1
          valid(iadara)=ptdesc
          descri(ptdesc)=0
        endif
        descri(valid(iadara))=descri(valid(iadara))+1
c       adresse de la valeur de la borne
        adrval=adrval+1
        if(adrval.ge.sizmem-1)then
          print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
          nberr=nberr+1
          return
        endif
        mem(adrval) = 1
        ptdesc=ptdesc+1
        descri(ptdesc)=adrval
        if(codgen)print*,'[borne1] formelle en adrval'
      else
c       borne reel = 1
        if(extern(iadara).le.1)then
          descri(valid(iadara))=descri(valid(iadara))+1
          ptdesc=ptdesc+1
c         valeur de la borne   mini
          descri(ptdesc)=1
        endif
      endif
      return
   54 continue
c     [full_chaine]
      if(codgen)print*,'[full_chaine]   i:',ivalnam(iadr)
      if(abs(typnam(iadr)).eq.chaine.or.abs(typnam(iadr)).eq.fchaine)
     +then
        if(typnam(iadr).lt.0)then
c         variable formelle
          call zgpshc(0.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zgpshc(-1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zggen1(substr,gener,sizgen,ptgen,codgen,chaine,' ')
        else
cx          call zgpshc(1.d00,entier,gener,sizgen,ptgen
cx     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
cx          call zgpshc(dble(ivalnam(iadr)),entier,gener,sizgen,ptgen
cx     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zgpshc(0.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zgpshc(-1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call zggen1(substr,gener,sizgen,ptgen,codgen,chaine,' ')
        endif
      endif
      return
   55 continue
c     [err_id_non_dcl]
      print*,'######## warning: identificateur non declare'
      goto 9998
      return
   56 continue
c     [ref_array]
      ptrfar=ptrfar+1
      refara(ptrfar)=iadr
      nbindi(ptrfar)=0
      return
   57 continue
c     [fin_ref_array]
      iadr=refara(ptrfar)
      if(codgen)print*,'[fin_ref_array]',iadr,nbindi(ptrfar)
c     on gueule si le nombre d'indices declares est different du nombre
c     d'indices utilises, sauf si ce dernier est nul
      if(    nbindi(ptrfar).ne.descri(valid(iadr))/2
     &  .and.nbindi(ptrfar).ne.0)then
        print*,'#########ERREUR DE NOMBRE D"INDICES'
        print*,'NOMBRE D''INDICES DECLARES:',descri(valid(iadr))/2
        print*,'NOMBRE D''INDICES POUR LA REFERENCE:',nbindi(ptrfar)
        print*,'"',(name(refnam(iadr)+i-1),i=1,siznam(iadr)),'"'
        nberr=nberr+1
      endif
c     genere la mise en pile des extremas
      do i=1,nbindi(ptrfar)*2
        if(typnam(iadr).lt.0)then
c         parametre formel, on ne connait que les adresses des extremas
         call zggen2(pushid,descri(valid(iadr)+i),gener,sizgen,ptgen
     +        ,codgen,entier,' ')
        else
c         variable normale, on connait la valeur des extremas
          call zgpshc(dble(descri(valid(iadr)+i)),entier
     +     ,gener,sizgen,ptgen,rmem,mem,dmem,sizmem,adrval,codgen,faux)
        endif
      enddo
c     genere calcul adresse element tableau, nombre d''indices
      if(nbindi(ptrfar).eq.0)then
        if(codgen)then
          print*,'variable scalaire de type',typnam(iadr)
     +          ,'   "',zgtype(typnam(iadr)),'"'
        endif
      else
c       tableau   on sauve l'adresse de generation de l'offset
        adoffs=ptgen+1
        if(codgen)then
          print*,'tableau variable d''adresse',adrgen(iadr)
     +          ,' on genere offset'
          print*,' de type',typnam(iadr),'   "',zgtype(typnam(iadr)),'"'
        endif
        call zggen3(offset,nbindi(ptrfar),adrgen(iadr),gener,sizgen
     +            ,ptgen,codgen,typnam(iadr),' ')
      endif
      ptrfar=ptrfar-1
      return
   58 continue
c     [vrais_exp]
      vexp=.true.
      return
   59 continue
c     [substr2]
      if(codgen)print*,'[substr2]  i:j'
      call zggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir)
      return
   60 continue
c     [substr1]
      if(codgen)print*,'[substr1]   i:',ivalnam(iadr)
      call zgpshc(dble(ivalnam(iadr)),entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      call zggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir)
      return
   61 continue
c     [add_indice]
      nbindi(ptrfar)=nbindi(ptrfar)+1
      return
   62 continue
c     [deb_parameter]
      fparameter=.true.
      return
   63 continue
c     [fin_parameter]
      fparameter=.false.
      return
   64 continue
c     [adr_param]
c     adresse de l'identificateur    parameter
      adparame=iadr
      if(typnam(iadr).eq.entier)then
        typnam(iadr)=pentier
      elseif(typnam(iadr).eq.reel)then
        typnam(iadr)=preel
      elseif(typnam(iadr).eq.double)then
        typnam(iadr)=pdouble
      elseif(typnam(iadr).eq.bool)then
        typnam(iadr)=pbool
      else
        print*,'ERREUR adr_param type inconnu',typnam(iadr),iadr
        nberr=nberr+1
      endif
      return
   65 continue
c     [err_param_non_dcl]
      print*,'######## erreur: parameter non declare avant son'
     +        ,' affectation'
      nberr=nberr+1
      goto 9998
      return
   66 continue
c     [dcl_label]
      if(codgen)print*,ptgen,' : ','[dcl_label]'
      typden=label
      write(ident,'(i5)')ival
      sizden=5
      i=zgtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.vrais)then
c       [resoudre_label]
        if(valid(iadr).eq.vide)then
          print*,'##########erreur , label deja declare'
          nberr=nberr+1
          mem(1)=adrval
          gener(2)=ptgen
          return
        endif
        adrgen(iadr)=ptgen+1
        j=valid(iadr)
        valid(iadr)=vide
2200    continue
        if(j.ne.vide)then
          k=j
          j=gener(j)
          if(codgen)then
            print*,'   dcl_label:en ',k,' on met: ',adrgen(iadr)
          endif
          gener(k)=adrgen(iadr)
          goto 2200
        endif
      else
        call zgdcl(ident,sizden,typden,typnam,name,refnam,
     & siznam,nbname,nbcara,iadr,valid,adrgen)
        adrgen(iadr)=ptgen+1
      endif
c     teste si c'est le label d'une boucle do
      if(ptfor.gt.0)then
        if(valab(ptfor).eq.ival)then
          if(codgen)then
            print*,'  dcl_label:on execute l''action [end_for]'
          endif
          goto 12345
        endif
      endif
      return
   67 continue
c     [goto]
      if(codgen)print*,ptgen,' : ','[goto]'
      write(ident,'(i5)')ival
      sizden=5
      i=zgtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call zgdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call zggen2(goto,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
        valid(iadr)=ptgen
      else
        call zggen2(goto,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
      endif
      return
   68 continue
c     [ini_goto]
      if(codgen)print*,ptgen,' : ','[ini_goto]'
      ptoper=0
      return
   69 continue
c     [add_goto]
      if(codgen)print*,ptgen,' : ','[add_goto]'
      write(ident,'(i5)')ival
      sizden=5
      i=zgtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call zgdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call zggen2(pushid,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
        valid(iadr)=ptgen
      else
        call zggen2(pushid,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
      endif
      ptoper=ptoper+1
      return
   70 continue
c     [goto_index]
      if(codgen)print*,ptgen,' : ','[goto_index]',ptoper
      call zggen2(gotoid,ptoper,gener,sizgen,ptgen,codgen,entier,' ')
      return
   71 continue
c     [set_io_etiq6]
      call zgpshc(6.d00,entier,gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      call zggen1(io,gener,sizgen,ptgen,codgen,entier,' ')
      return
   72 continue
c     [push_constante]
      ptcst=ptcst+1
      if(expcst)then
        const(ptcst)=rval
        if(codgen)print*,ptcst,' // ','[push_constante] ',rval
     +    ,' typ=',typval,'  "',ident(1:sizden),'"'
      else
        call zgpshc(rval,typval,gener,sizgen,ptgen,rmem,mem,dmem,sizmem
     +         ,adrval,codgen,faux)
      endif
      typcst(ptcst)=typval
      return
   73 continue
c     [incr_ptcst]
      if(codgen)print*,'[incr_ptcst]',ptcst
      ptcst=ptcst+1
      typcst(ptcst)=typnam(iadpro)
      return
   74 continue
c     [push_id]
      if(codgen)then
         print*,ptcst,' // ','[push_id] ',adrgen(iadr)
     +   ,' typnam=',typnam(iadr)
         print*,'   adoffs=',adoffs,' ptgen=',ptgen
      endif
      indir=' '
      if(typnam(iadr).lt.0)then
       indir='*'
      endif
c     teste si est precede par offset
      if(adoffs.eq.ptgen-2)then
        call zggen2(pushta,adrgen(iadr),gener,sizgen,ptgen,codgen
     +         ,typnam(iadr),indir)
      else
        call zggen2(pushid,adrgen(iadr),gener,sizgen,ptgen,codgen
     +           ,typnam(iadr),indir)
      endif
      if(codgen)
     +print*,'   name="',(name(refnam(iadr)+i-1),i=1,siznam(iadr)),'"'
      ptcst=ptcst+1
      typcst(ptcst)=typnam(iadr)
      return
   75 continue
c     [set_io]
      call zggen1(io,gener,sizgen,ptgen,codgen,entier,' ')
      return
   76 continue
c     [goto_err_io]
      if(codgen)print*,ptgen,' : ','[goto_err_io]'
      write(ident,'(i5)')ival
      sizden=5
      i=zgtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call zgdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call zggen2(ioerr,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
        valid(iadr)=ptgen
      else
        call zggen2(ioerr,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
      endif
      return
   77 continue
c     [goto_end_io]
      if(codgen)then
         print*,ptgen,' : ','[goto_end_io]'
         print*,'   ival=',ival
      endif
      write(ident,'(i5)')ival
      sizden=5
      i=zgtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call zgdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call zggen2(ioend,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
        valid(iadr)=ptgen
      else
        call zggen2(ioend,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ')
      endif
      return
   78 continue
c     [conv_int]
      call zgconv(entier,gener,sizgen,ptgen,codgen)
      return
   79 continue
c     [close]
      if(codgen)print*,'[close]'
      call zggen1(close,gener,sizgen,ptgen,codgen,entier,' ')
      return
   80 continue
c     [open]
      if(codgen)print*,'[open]'
      call zggen1(open,gener,sizgen,ptgen,codgen,entier,' ')
      return
   81 continue
c     [read_buf]
      if(codgen)print*,'[read_buf]'
      call zggen1(readbf,gener,sizgen,ptgen,codgen,entier,' ')
      return
   82 continue
c     [init_for]
      if(codgen)print*,ptgen,' : ','[init_for]',' en ',ptgen+1
      ptfor=ptfor+1
      debfor(ptfor)=vide
      if(adrval.ge.sizmem-3)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        nberr=nberr+1
        return
      endif
      adrval=adrval+1
      adstep(ptfor)=adrval
      adrval=adrval+1
      aduntl(ptfor)=adrval
      adindx(ptfor)=vide
      adiidx(ptfor)=vide
      adaffe(ptfor)=vide
      addeb(ptfor)=vide
      adfin(ptfor)=vide
      valab(ptfor)=vide
      return
   83 continue
c     [for]
      if(codgen)print*,ptgen,' : ','[for]',' en ',ptgen+1
      adindx(ptfor)=adrgen(iadr)
      adiidx(ptfor)=iadr
      return
   84 continue
c     [for_print]
      if(codgen)print*,'[for_print]'
c     goto sur affectation
      call zggen2(goto,adaffe(ptfor),gener,sizgen,ptgen,codgen,adress
     +          ,' ')
c     adresse debut des objets a imprimes
      addeb(ptfor)=ptgen+1
      return
   85 continue
c     [affect_print]
      if(codgen)print*,'[affect_print]'
c     2 instructions nulles
      if(ptgen.ge.sizgen-2)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
      endif
      ptgen=ptgen+1
      gener(ptgen)=0
      ptgen=ptgen+1
      gener(ptgen)=0
      adaffe(ptfor)=ptgen+1
c     resout le goto indefini sur adaffe
      gener(addeb(ptfor)-1)=adaffe(ptfor)
      return
   86 continue
c     [back]
      if(codgen)print*,'[back]',ptgen
      ptgen=ptgen-1
      return
   87 continue
c     [updfor]
      if(codgen)print*,'[updfor]'
c     update de l'adresse de l'index de boucle
      adindx(ptfor)=adrgen(iadr)
      adiidx(ptfor)=iadr
      return
   88 continue
c     [egal]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[egal] '
     + ,' "',(name(refnam(adegal)+i-1),i=1,siznam(adegal)),'"'
     + ,' typ=',typnam(adegal)
        if(typnam(adegal).ne.chaine)then
          call zgpshc(const(ptcst),typcst(ptcst),gener,sizgen,ptgen
     +      ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
        endif
        expcst=.false.
      endif
      if(typnam(adegal).ne.chaine)then
c       gener une convertion dans le type de la variable
        call zgconv(typnam(adegal),gener,sizgen,ptgen,codgen)
      endif
      call zggen1(egal,gener,sizgen,ptgen,codgen,typnam(adegal),' ')
      if(codgen)print*,ptgen,' : [egal] ','adegal=',adegal
     +  ,' adrgen=',adrgen(adegal)
      return
   89 continue
c     [until]
      if(codgen)print*,'[until]'
c     gener debut affectation de l'expression au until
      indir=' '
      call zggen2(pushad,aduntl(ptfor),gener,sizgen,ptgen,codgen
     +       ,typnam(adiidx(ptfor)),indir)
      return
   90 continue
c     [step]
      if(codgen)print*,'[step]'
      indir=' '
c     gener la fin de l'affectation de l'expression a until
      call zgconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen)
      call zggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +       ,indir)
c     debut step
      call zggen2(pushad,adstep(ptfor),gener,sizgen,ptgen,codgen
     +    ,typnam(adiidx(ptfor)),indir)
      return
   91 continue
c     [step1]
      if(codgen)print*,'[step1]'
      indir=' '
c     gener la fin de l'affectation de l'expression a until
      call zgconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen)
      call zggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +        ,indir)
c     debut step1
      call zggen2(pushad,adstep(ptfor),gener,sizgen,ptgen,codgen,
     +        typnam(adiidx(ptfor)),indir)
      call zgpshc(1.d00,typnam(adiidx(ptfor)),gener,sizgen,ptgen
     +           ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
      return
   92 continue
c     [do_for]
      if(codgen)print*,ptgen,' : ','[do_fort]',' en ',ptgen+1
      indir=' '
c       gener la fin de l'affectation du step
      call zgconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen)
      call zggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +       ,indir)
c     debut for
      if(debfor(ptfor).eq.vide)debfor(ptfor)=ptgen+1
      if(codgen)print*,'  ptfor=',ptfor,' debfor=',debfor(ptfor)
c     gener:
c       pushid index
c       pushid until
c       pushid step
c       for    label
      indir=' '
      if(typnam(adiidx(ptfor)).lt.0)then
        indir='*'
      endif
      call zggen2(pushid,adindx(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir)
      call zggen2(pushid,aduntl(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),' ')
      call zggen2(pushid,adstep(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),' ')
      call zggen2(for,vide,gener,sizgen,ptgen,codgen,entier,' ')
      return
   93 continue
c     [do_for_print]
      if(codgen)print*,'[do_for_print]'
c     goto debut des objets a imprimes
      call zggen2(goto,addeb(ptfor),gener,sizgen,ptgen,codgen,adress
     +          ,' ')
c     adresse fin
      adfin(ptfor)=ptgen+1
c     resout le goto sur adfin
      gener(adaffe(ptfor)-2)=goto +1000*adress
      gener(adaffe(ptfor)-1)=adfin(ptfor)
      return
   94 continue
c     [push_adr]
      indir=' '
      if(typnam(iadr).lt.0)then
        indir='*'
      endif
      if(codgen)then
         print*,'[push_adr] typnam=',typnam(iadr)
     +         ,' ivalnam=',ivalnam(iadr),' adrgen=',adrgen(iadr)
         print*,'ptgen=',ptgen,' adoffs=',adoffs
      endif
c     teste si est precede par offset
      if(adoffs.ne.ptgen-2)then
        if(  abs(typnam(iadr)).eq.fentier
     +   .or.abs(typnam(iadr)).eq.freel
     +   .or.abs(typnam(iadr)).eq.fbool
     +   .or.abs(typnam(iadr)).eq.fdouble
     +   .or.abs(typnam(iadr)).eq.fchaine
     +  )then
          call zggen2(pushad,ivalnam(iadr),gener,sizgen,ptgen,codgen
     +        ,typnam(iadr),indir)
        else
          call zggen2(pushad,adrgen(iadr),gener,sizgen,ptgen,codgen
     +              ,typnam(iadr),indir)
        endif
      else
        call zggen2(pushat,adrgen(iadr),gener,sizgen,ptgen,codgen
     +       ,typnam(iadr),indir)
      endif
      adegal=iadr
      return
   95 continue
c     [read]
      if(codgen)print*,'[read]'
      call zggen1(read,gener,sizgen,ptgen,codgen,typnam(adegal),' ')
      return
   96 continue
c     [flush]
      if(codgen)print*,'[flush]'
      call zggen1(flush,gener,sizgen,ptgen,codgen,entier,' ')
      return
   97 continue
c     [print]
      if(codgen)print*,'[print]'
      call zggen1(print,gener,sizgen,ptgen,codgen,entier,' ')
      return
   98 continue
c     [trace]
      if(codgen)print*,'[trace] '
c     trace de ce que l'on tape sur la console
      if(ident(1:sizden).eq.'tty')then
        if(tracet.eq.99)then
          close(99)
        endif
        tracet=0
        mem(1)=adrval
        gener(2)=ptgen
        return
      elseif(tracet.eq.99)then
        print*,'####Warning vous aviez deja un fichier de trace'
        close(99)
      endif
      tracet=99
      open(99,file=ident(1:sizden),form='formatted',err=5502,iostat=ist)
      mem(1)=adrval
      gener(2)=ptgen
      return
5502  continue
      print*,'##########erreur dans open de la trace, on ne fait rien'
c      call error_$print(ist)
      print*,'          status=',ist
      return
   99 continue
c     [wait]
      call zggen1(wait,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      return
  100 continue
c     [include]
      if(codgen)print*,'[include]'
      if(nuetiq.eq.consol.or.nuetiq.le.0)then
        oldetiq=nuetiq
      endif
      if(nuetiq.eq.consol.or.nuetiq.le.0)then
        nuetiq=20
      else
        nuetiq=nuetiq+1
      endif
      if(nuetiq.gt.98)then
        print*,'#### ERREUR: TROP D''IMBRICATIONS D''INCLUDE'
        nuetiq=98
        mem(1)=adrval
        gener(2)=ptgen
        nberr=nberr+1
        return
      endif
      i=0
      open(nuetiq,file=ident(1:sizden),form='formatted',err=9401
     & ,status='old',iostat=ist)
9402  continue
      mem(1)=adrval
      gener(2)=ptgen
      return
9401  continue
      if(i.lt.mxdirs)then
        i=i+1
        call zgpack(dir(i),l)
        if(codgen)print*,'on essai:"',dir(i)(1:l)//ident(1:sizden),'"'
        open(nuetiq,file=dir(i)(1:l)//ident(1:sizden)
     +    ,form='formatted',err=9401,status='old',iostat=ist)
        goto 9402
      endif
      print*,'#########erreur dans open de include: on ne fait rien'
      print*,'############ sur etiquette logique:',nuetiq
      print*,' status=',ist
      if(nuetiq.le.20)then
        nuetiq=oldetiq
      else
        nuetiq=nuetiq-1
      endif
      nberr=nberr+1
      return
  101 continue
c     [help]
c       si on n'est pas sur la console , on ne fait rien
      if(nuetiq.ne.consol.and.nuetiq.gt.0)then
        mem(1)=adrval
        gener(2)=ptgen
        return
      endif
      ciden1='@' // ident(:12)
      open(2,file='/udd/saltel/language/zg.help')
      rewind 2
5600  continue
      call zgread(2,'(a77)',ferr,fend,help)
      if(fend)goto 5602
      idx=index(help,ciden1(:sizden+1))
      if(idx.eq.0) goto 5600
      help(idx:idx)=' '
      write(*,*)help
      ii=1
5601  continue
      call zgread(2,'(a77)',ferr,fend,help)
      if(fend)goto 5603
      ii=ii+1
      idx=index(help,'@')
      if(idx.ne.0) then
       help(idx:idx)=' '
      endif
      write(*,*)help
      if(mod(ii,15).eq.0) then
        call zgread(5,'(a77)',ferr,fend,help)
        if(ferr)goto 5601
        if(help(1:1).ne.' ')goto 5603
      endif
      goto 5601
5602  continue
      print *,' erreur help: mot cle inconnu :',ciden1,
     & 'nombre de caracteres :',sizden
      rewind 2
c     on liste tout
      goto 5601
5603  continue
      close(2)
      return
  102 continue
c     [if]
      ptif=ptif+1
      finif(ptif)=vide
      alors(ptif)=vide
      return
  103 continue
c     [then]
c     [if_not_goto]
      call zggen2(ifnogo,vide,gener,sizgen,ptgen,codgen,adress,' ')
c     on met vide car on ne sait pas ou est la fin des instructions du t
c     sauve adresse du ifnogo
      alors(ptif)=ptgen
      if(codgen)print*,ptgen-1,' : ','[if_not_goto]',' en ',ptgen
      return
  104 continue
c     [endif]
      if(alors(ptif).ne.vide)then
c       il y a eu un then juste avant le endif
        gener(alors(ptif))=ptgen+1
      endif
      if(finif(ptif).ne.vide)then
c       il y a eu au moins un else ou un elseif
        j=finif(ptif)
3700    continue
        if(j.ne.vide)then
          k=j
          j=gener(j)
          gener(k)=ptgen+1
          goto 3700
        endif
      endif
      ptif=ptif-1
      return
  105 continue
c     [elseif]
      call zggen2(goto,finif(ptif),gener,sizgen,ptgen,codgen,adress,' ')
c     chainage a l'envers des alternatives else ou elseif sur la fin du
      finif(ptif)=ptgen
      gener(alors(ptif))=ptgen+1
      alors(ptif)=vide
      if(codgen)print*,ptgen-1,' --> ','[elseif]',' en ',ptgen
      return
  106 continue
c     [for_label]
      if(codgen)print*,'[for_label]',ival,ptfor
      valab(ptfor)=ival
      return
  107 continue
c     [exp_const]
      expcst=.true.
      if(codgen)print*,ptcst,' // ','[exp_const] '
      ptcst=0
      return
  108 continue
c     [ou]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[ou] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).eq.vrais.or.const(ptcst+1).eq.vrais)then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(ou,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  109 continue
c     [et]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[et] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).eq.vrais.and.const(ptcst+1).eq.vrais)then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(et,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  110 continue
c     [gt]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[gt] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).gt.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(gt,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  111 continue
c     [lt]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[lt] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).lt.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(lt,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  112 continue
c     [eq]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[eq] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).eq.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(eq,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  113 continue
c     [ge]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[ge] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).ge.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(ge,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  114 continue
c     [le]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[le] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).le.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(le,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  115 continue
c     [ne]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[ne] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).ne.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(ne,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  116 continue
c     [not]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[not] ',const(ptcst)
        if(const(ptcst).eq.faux)then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call zggen1(not,gener,sizgen,ptgen,codgen,bool,' ')
      endif
      typcst(ptcst)=entier
      return
  117 continue
c     [add2]
      ptcst=ptcst-1
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[add2] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)+const(ptcst+1)
      else
        call zggen1(add2,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  118 continue
c     [sub2]
      ptcst=ptcst-1
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[sub2] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)-const(ptcst+1)
      else
        call zggen1(sub2,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  119 continue
c     [conc2]
      ptcst=ptcst-1
      if(codgen)print*,ptcst,' // ','[conc2] '
      call zggen1(conc2,gener,sizgen,ptgen,codgen,chaine,' ')
      return
  120 continue
c     [mul]
      ptcst=ptcst-1
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[mul2] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)*const(ptcst+1)
      else
        call zggen1(mul,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  121 continue
c     [div]
      ptcst=ptcst-1
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[div] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(typcst(ptcst).eq.entier.and.typcst(ptcst+1).eq.entier)then
          const(ptcst)=int(const(ptcst))/int(const(ptcst+1))
        else
          const(ptcst)=const(ptcst)/const(ptcst+1)
        endif
        typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      else
        typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
        call zggen1(div,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  122 continue
c     [add1]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[add1] ',const(ptcst)
      else
        call zggen1(add1,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  123 continue
c     [sub1]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[sub1] ',const(ptcst)
        const(ptcst)=-const(ptcst)
      else
        call zggen1(sub1,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  124 continue
c     [exp]
      ptcst=ptcst-1
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[exponentielle] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)**const(ptcst+1)
      else
        call zggen1(expo,gener,sizgen,ptgen,codgen,typcst(ptcst),' ')
      endif
      return
  125 continue
c     [valeur]
c     affect a rval une valeur
      if(typval.eq.990)then
c       pi
        typval=double
        rval=3.14159265358979
      elseif(typval.eq.991)then
c       true,oui,vrais
        typval=entier
        ival=oui
        rval=oui
      elseif(typval.eq.992)then
c       false,faux,non
        typval=entier
        ival=non
        rval=non
      else
c      inconnu?
        print*,'erreur valeur de ce mot_cle non implementee?..',typval
        nberr=nberr+1
      endif
      return
  126 continue
c     [fonction]
      call zggen3(foncin,cparam(ptoper),oper(ptoper)
     +     ,gener,sizgen,ptgen,codgen,entier,' ')
      if(codgen)then
        print*,ptgen-2,' : ','[fonction_interne] '
        print*,ptgen-1,' : ','nombre de parametres',cparam(ptoper)
        print*,ptgen,' : ','numero de la fonction',oper(ptoper)
      endif
      if( oper(ptoper).eq.513
     +.or.oper(ptoper).eq.514
     +.or.oper(ptoper).eq.521
     +.or.oper(ptoper).eq.523)then
        typcst(ptcst)=entier
      elseif( oper(ptoper).eq.517
     +.or.oper(ptoper).eq.519
     +.or.oper(ptoper).eq.520)then
        typcst(ptcst)=reel
      elseif( oper(ptoper).eq.518)then
        typcst(ptcst)=double
      endif
      if(codgen)print*,'  type=',typcst(ptcst),' ptcst=',ptcst
      ptoper=ptoper-1
      return
  127 continue
c     [get_idfonction]
      ptoper=ptoper+1
      oper(ptoper)=typval
      cparam(ptoper)=0
      return
  128 continue
c     [errmotcle]
      print*,'######### erreur:de mots cles'
     &              ,' recuperation sur '';'' ou ''end'' '
      nberr=nberr+1
      goto 9998
      return
  129 continue
c     [errparenthese]
      print*,'######## erreur de parenthesage'
     &              ,' recuperation sur '';'' ou '')'' ou ''('' '
      nberr=nberr+1
      goto 9998
      return
  130 continue
c     [errident]
      print*,'######## erreur: manque identificateur'
     &              ,' recuperation sur '';'' ou ''end'' '
      nberr=nberr+1
      goto 9998
      return
  131 continue
c     [errdata]
      print*,'######### erreur: dans definition des data'
     &              ,' recuperation sur ''/'' ou ''end'' '
      nberr=nberr+1
      goto 9998
      return
      end
