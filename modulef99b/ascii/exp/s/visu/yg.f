      logical function yg(act,gener,sizgen,mem,rmem,dmem,sizmem
     +                                                ,ptbut,token)
c     pour generation de code , tableau et pointeur courant
      integer sizmem,sizgen,ptbut,token
      integer act,gener(sizgen),mem(sizmem)
      real rmem(sizmem)
      double precision dmem(sizmem/2)
c*****************************************************************
      include 'td2d.ins'
      include 'genere.ins'
      include 'bds.ins'
      external analy1,action
      logical analy1
      logical action
      external stereo
      integer stereo
      integer pticod,get_obj,find_obj
      external pticod,get_obj,find_obj
      external ygtnam,ygtype,valmotcle
      integer valmotcle,ygtnam
      character*12 ygtype
      external longg
      integer longg
c*****************************************************************
      save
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
      integer finif(mxval),alors(mxval),debif(mxval),ptif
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
      parameter(mxdirs=16)
      character*80 dir(mxdirs)
      integer mem1
c-------------------------------------------------------------
      integer iad,isize,iadara,ist,i,j,k,l,n,iadpro,iadr
      integer iretur,ii,is,nbcar,adegal,indx,repet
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
c-----------------------gestion--------------------------------------
      integer nfic,status
      real ecart
      character*255 buf
      integer lbuf
      integer count
      real xxcp,yycp,p0(3),xx1,xx2,yy1,yy2,dx,dy
      logical exst
      character*64 exec_file
c-------------------------------------------------------------
      data count/0/
8888  format(10x,a80)
c      print*,'initialisation des data des actions de YG '
c     regles de recherche des 'include' pour l'interpreteur
      dir(1)='include/'
      dir(2)='s/'
      dir(3)='com/'
      dir(4)='../'
      dir(5)='~/'
      dir(6)='~/s/'
      dir(7)='~/com/'
      dir(8)='~/include/'
      dir(9)=prefix(1:lprefix)
      dir(10)=prefix(1:lprefix)//'include/'
      dir(11)=prefix(1:lprefix)//'gram/'
      dir(12)=prefix(1:lprefix)//'visu/'
      dir(13)=prefix(1:lprefix)//'bout/'
      dir(14)=prefix(1:lprefix)//'gram/'
      dir(15)=prefix(1:lprefix)//'lg/'
      dir(16)=prefix(1:lprefix)//'emc2/'
      yg=.true.
       
      if(act.eq.0)return
      if(act.eq.-1)then
      if(codgen)print*,'[init des actions]  count=' ,count
        print*,'initialisation du code des actions de YG'
        gener(1)=0
        gener(2)=2
        ptgen=gener(2)
        adrval=mem(1)
        mem1=mem(1)
        ptstk=0
        ptoper=0
        ptbuf=80
        yg=.true.
        codgen=.false.
        listing=.false.
cx        tracet=0
cx        call trace(' ',tracet)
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
c      action d'initialisation de gestion
c        print*,'adrval=',adrval,' mem(1)=',mem(1)
c        print*,'gener(1)=',gener(1),' inproc= ',inproc
c        print*,'gener(2)=',gener(2),' ptgen=',ptgen
      if(count.eq.0)then
        count=count+1
        call lookk
      endif
      pxy=0
      yg= analy1(action,0,ptbut)   ! init des actions du niveau sup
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
     +    ,  131,  132,  133,  134,  135,  136,  137,  138,  139,  140
     +    ,  141,  142,  143,  144,  145,  146,  147,  148,  149,  150
     +            ),act -    0
      goto(  151,  152,  153,  154,  155,  156,  157,  158,  159,  160
     +    ,  161,  162,  163,  164,  165,  166,  167,  168,  169,  170
     +    ,  171,  172,  173,  174,  175,  176,  177,  178,  179,  180
     +    ,  181,  182,  183,  184,  185,  186,  187,  188,  189,  190
     +    ,  191,  192,  193,  194,  195,  196,  197,  198,  199,  200
     +    ,  201,  202,  203,  204,  205,  206,  207,  208,  209,  210
     +    ,  211,  212,  213,  214,  215,  216,  217,  218,  219,  220
     +    ,  221,  222,  223,  224,  225,  226
     +            ),act -  150
        print*,'action inconnue!...',act
        call tilt
      
    1 continue
c     [init_compilation]
      print*,'[init_compilation]'
      call ygpshc(1.d00,entier,gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,vrais,start,inproc)
      return
    2 continue
c     [run]
       print*,'[run]: Taille du code genere:',ptgen
       print*,'[run]: Taille memoire necessaire pour execution:',adrval
       print*,'[run]: Adresse premiere instruction:',gener(1)
       if(adrval.ge.sizmem-1)then
         print*,'RUN:ATTENTION plus de place memoire!....'
         print*,'      adrval',adrval,' >= ','sizmem',sizmem-1
         nberr=nberr+1
       endif
      if((nuetiq.eq.consol.or.nuetiq.le.0)
     +.and.ptif.eq.0.and.ptfor.eq.0.and..not.inproc
     + .and.nberr.eq.0.and.nbudef.eq.0.and.adrval.lt.sizmem-1)then
        mem(1)=adrval
        gener(2)=ptgen
        call ygrun(gener,sizgen,mem,rmem,dmem,sizmem,start)
      else
        if(nuetiq.eq.consol.or.nuetiq.le.0)then
          n=1
        else
          n=20-nuetiq+1
        endif
        if(nberr.ne.0)then
          print*,'RUN: ATTENTION: nombre d''erreur(s)=',nberr
        endif
        if(nbudef.ne.0)then
          print*,'RUN:ATTENTION: ',nbudef,' objet(s) non declare(s)'
        endif
        if(ptif.ne.0)then
          print*,'RUN:ATTENTION:on est dans un ''IF'' :'
     +          ,' imbrication=',ptif
        endif
        if(inproc)then
          print*,'RUN:ATTENTION:on est dans une PROCEDURE'
        endif
        if(ptfor.ne.0)then
          print*,'RUN:ATTENTION:on est dans un ''FOR'' :'
     +          ,' imbrication=',ptfor
        endif
        if(n.ne.1)then
          print*,'RUN:ATTENTION:on est dans un ''INCLUDE'' :'
     +          ,' imbrication=',n
        endif
        print*,' ON TENTE LE COUP'
        mem(1)=adrval
        gener(2)=ptgen
        call ygrun(gener,sizgen,mem,rmem,dmem,sizmem,start)
      endif
      return
    3 continue
c     [end_prog]
      return
    4 continue
c     [interactif]
      if(nbbout.ne.0)then
        infile=non
        outfil=ptout
      else
        print*,'ON NE PEUT PAS PASSER EN INTERACTIF CAR IL N''Y A PAS'  #FR
     +        ,' DE SOURIS.....'                                        #FR
c       print*,'WE CAT NOT SWITCH TO INTERACTIV MODE BECAUSE THER IS '  #GB
c    +        ,' NO MOUSE.....'                                         #GB
      endif
      return
    5 continue
c     [niveau_sup]
      if(token.gt.0)then
c          print*,'PPYG: passe au niveau sup: token=',token
c     +          ,' ptbut=',ptbut
        if(infile.eq.non)then
          yg=analy1(action,token,ptbut)  ! analyseur pour niveau sup
        else
          print*,'PPYG:ERROR TOKEN=',TOKEN,' INFILE=OUI'
          if(sizden.gt.0.and.sizden.lt.255)then
            print*,'        identificateur:''',ident(1:sizden),''''
          endif
          do i=1,80
            buf(i:i)=' '
          enddo
          buf(ptbuf:ptbuf)='!'
          write(*,8888)buf
          call dring
        endif
c      else ! generalement un help
c          print*,'PPYG:ERROR TOKEN=',TOKEN
      endif 
      return
    6 continue
c     [compil]
       infile=oui
       outfil=0  
      return
    7 continue
c     <test_id>
      i=ygtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.vrais)then
c        print*,'   predicat <test_id> ',ident(1:sizden), ' existe'
        yg=.true.
      else
c        print*,'   predicat <test_id> ',ident(1:sizden),' n''existe pas'
        yg=.false.
      endif
      return
    8 continue
c     [err_id_deja_dcl]
      print*,'######## WARNING identificateur deja declare'             #FR
c     print*,'######## WARNING identifier is still defined'             #GB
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
    9 continue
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
      call ygdcl(ident,sizden,typden,typnam,name,refnam,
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
   10 continue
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
          if(adrval.ge.sizmem-2)then  ! car on prend 2 places pour un parametre
            print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                   #FR
c           print*,'ERROR:NO MORE MEMORY!....'                          #GB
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
          adrval=adrval+1 ! la place suplementaire ( taille texte)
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
        if(typnam(iadara).eq.double)then
          is=is*2
        elseif(typnam(iadara).eq.chaine)then
          is=is*ivalnam(iadara) +1
        elseif(typnam(iadara).eq.fchaine)then
          is=is*fncara(iadara)  +1
        endif
        if(extern(iadara).le.1)then
          if(extern(iadara).eq.1)then   ! common
            extern(iadara)=2
          endif
          adrval=adrval+1
          if(adrval.ge.sizmem-1)then
            print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                   #FR
c           print*,'ERROR:NO MORE MEMORY!....'                          #GB
            nberr=nberr+1
            return
          endif
          if(typnam(iadara).eq.double)then
            if(mod(adrval+1,2).eq.0)then
              adrval=adrval+1
            endif
          endif
          if(adrval.ge.sizmem-is-2)then
            print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                   #FR
c           print*,'ERROR:NO MORE MEMORY!....'                          #GB
            nberr=nberr+1
            return
          endif
          adrgen(iadara)=adrval
          if(typnam(iadara).eq.chaine.or.typnam(iadara).eq.fchaine)then
            if(codgen)then
              print*,'on met la taille de la chaine en memoire'
              print*,'nbcarac=',nbcarac,' iadara=',iadara,' adrgen()='
     +          ,adrgen(iadara)
            endif
            mem(adrgen(iadara))=nbcarac    ! on met la taille en memoire
            do i=1,is
              mem(adrval+i)=ichar(' ') ! on met des blancs dans la chaine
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
   11 continue
c     [addparam]
      if(codgen)print*,'[addparam]  cparam=',cparam(ptoper)
     +            ,' ptoper',ptoper
      cparam(ptoper)=cparam(ptoper)+1
      return
   12 continue
c     [proc]
      typdcl=vide
      return
   13 continue
c     [in_proc]
      if(codgen)print*,'[in_proc]'
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' IN_PROC:OVERFLOW DE PTOPER : CHANGER MXOPER=',MXOPER   #FR
c       print*,' IN_PROC:OVERFLOW OF PTOPER : CHANGE  MXOPER=',MXOPER   #GB
        stop 'Overflow In_proc'
      endif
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
      elseif(typdcl.eq.dynamique)then
        oper(ptoper)=fdynamique
      else
        oper(ptoper)=proc
      endif
      cparam(ptoper)=0
c     les declarations suivantes sont celles des param formels
      paramf=.true.
      inproc=.true.
c     adresse de retour
      call ygpshc(1.d00,entier,gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,vrais,start,inproc)
      return
   14 continue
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
      if(listing)call yglist(nbname,name,refnam,siznam,typnam,adrgen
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
        if(  abs(typnam(i)).ne.proc
     +  .and.abs(typnam(i)).ne.fentier
     +  .and.abs(typnam(i)).ne.freel
     +  .and.abs(typnam(i)).ne.fbool
     +  .and.abs(typnam(i)).ne.fdouble
     +  .and.abs(typnam(i)).ne.fchaine
     +  .and.abs(typnam(i)).ne.fdynamique
     +  .and.extern(i).eq.0
     +  )then
c         case de libre  i
          if(abs(typnam(i)).eq.label)then
            if(adrgen(i).eq.vide)then
              print*,'###ERROR: label non declare:',                    #FR
c             print*,'###ERROR: undefined label:',                      #GB
     &        (name(refnam(i)+k-1),k=1,siznam(i))
              nbudef=nbudef+1
            endif
          endif
c          print*,i,' detruit:"',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
c         on essai de recupere cettte case
          j=i+1
7002      continue
          if(j.le.nbname)then
            if( abs(typnam(j)).eq.proc
     +      .or.abs(typnam(j)).eq.fentier
     +      .or.abs(typnam(j)).eq.freel
     +      .or.abs(typnam(j)).eq.fbool
     +      .or.abs(typnam(j)).eq.fdouble
     +      .or.abs(typnam(j)).eq.fchaine
     +      .or.abs(typnam(j)).eq.fdynamique
     +      .or.extern(j).gt.0
     +      )then
c             j doit etre garde. On recopie j dans i
              typnam(i)=typnam(j)
c             on ne garde que le nombre de param
              ptdesc=ptdesc+1
              descri(ptdesc)=descri(valid(j))
              valid(i)=ptdesc
c             teste si j est une variable externe
              if(  abs(typnam(j)).ne.proc
     +        .and.abs(typnam(j)).ne.fentier
     +        .and.abs(typnam(j)).ne.freel
     +        .and.abs(typnam(j)).ne.fbool
     +        .and.abs(typnam(j)).ne.fdouble
     +        .and.abs(typnam(j)).ne.fchaine
     +        .and.abs(typnam(j)).ne.fdynamique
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
            print*,'#####ATTENTION: PROCEDURE NON DEFINIE:',            #FR
c           print*,'#####WARNING: UNDEFINED PROCEDURE:',                #GB
     &      (name(refnam(i)+j-1),j=1,siznam(i))
     +      ,' adrgen=',adrgen(i)
            j=adrgen(i)
1000        continue
            if(j.lt.vide)then
              print*,'     appellee en:',j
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
     +    .and.abs(typnam(i)).ne.fdynamique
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
   15 continue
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
   16 continue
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
      elseif(typdcl.eq.dynamique)then
        typden=fdynamique
      elseif(typdcl.eq.vide)then
        typden=proc
      else
        print*,'DCL_FUNCT:TYPE INCONNU POUR CETTE FONCTION',typdcl      #FR
c       print*,'DCL_FUNCT:UNKNOWN TYPE FOR THAT FUNCTION',typdcl        #GB
      endif
      typdcl=typden
      if(codgen)print*,'[dcl_funct]',typdcl,typden
      call ygdcl(ident,sizden,typden,typnam,name,refnam,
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
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
c       print*,'ERROR:NO MORE MEMORY!....'                              #GB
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
   17 continue
c     [retour]
c     adresse de l'adresse de retour
      adrval=adrval+1
      if(adrval.ge.sizmem-1)then
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
C       print*,'ERROR:NO MORE MEMORY!....'                              #GB
        nberr=nberr+1
        return
      endif
      iretur=adrval
      if(ptgen.ge.sizgen-1)then
        print*,'ERROR:PLUS DE PLACE POUR CODE GENERE!...'               #FR
C       print*,'ERROR:NO MORE MEMORY FOR THE GENERATED CODE!...'        #GB
        ptgen=sizgen+1
        return
      endif
      ptgen=ptgen+1
      gener(ptgen)=iretur
      if(codgen)print*,ptgen,' --> adresse de l''adresse de retour'
     +            ,gener(ptgen)
      return
   18 continue
c     [deb_proc]
      if(codgen)print*,'[deb_proc] on a ',cparam(ptoper),' parametres'
      descri(valid(iadpro))=cparam(ptoper)
c     les declarations suivantes seront normales
      paramf=.false.
      call yggen2(debpro,cparam(ptoper),gener,sizgen,ptgen,codgen,proc
     +                     ,' ',start,inproc)
c     a la suite de debpro et du nombre de parametres, liste des adresses des param formel
      n=descri(valid(iadpro))
      l=descri(valid(iadpro)+1)
      if(ptgen.ge.sizgen-n-1)then
        print*,'ERROR:PLUS DE PLACE POUR CODE GENERE!...'               #FR
c       print*,'ERROR:NO MORE ROOM FOR GENERATED CODE!...'              #GB
        ptgen=sizgen+1
        return
      endif
      do i=1,n
         gener(ptgen+n-i+1)=descri(l)
         if(codgen)then
           print*,n-i+1,' : ',ptgen+n-i+1,'  -->'
     +           ,gener(ptgen+n-i+1)
           do j=1,nbname
            if( abs(adrgen(j)).eq.descri(l))then
              print*,'      de type:',typnam(j)
     +                           ,' ',ygtype(1000*typnam(j))
     +              ,' adrgen=',adrgen(i)
     +              ,' valid=',valid(j)
     +              ,': nom="',(name(refnam(j)+k-1),k=1,siznam(j)),'"'
              if(abs(typnam(j)).eq.chaine.or.abs(typnam(j)).eq.fchaine)
     +        then
                print*,'       nombre de caracteres:',ivalnam(j)
              endif
            endif
           enddo
         endif
         l=descri(l+1)
      enddo
      ptgen=ptgen+n
      typdcl=vide
      return
   19 continue
c     [return]
      if(codgen)print*,ptgen,' : ','[return]'
      indir=' '
      do i=1,nbname
        if(typnam(i).gt.0)then
          if(typnam(i).eq.dynamique)then
            if(codgen)then
              print*,'return libere variable dynamique adrgen',adrgen(i)
            endif
c           empile  adresse pointeur sur tableau
            call yggen2(pushid,adrgen(i)
     +         ,gener,sizgen,ptgen,codgen,adress,indir,start,inproc)
            call yggen3(foncgraph,1,valmotcle('free')
     +         ,gener,sizgen,ptgen,codgen,entier,indir,start,inproc)
          endif
        endif
      enddo
      if(typnam(iadpro).ne.proc)then
c       pour les functions on empile leur valeur
        if(codgen)print*,' empile la valeur en',ivalnam(iadpro)
        if(abs(typnam(iadpro)).eq.chaine
     + .or.abs(typnam(iadpro)).eq.fchaine)then
          if(codgen)print*,' Fonction character on met ses bornes'
          call ygpshc(1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          call ygpshc(dble(fncara(iadpro)),entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          call yggen1(substr,gener,sizgen,ptgen,codgen,fchaine,indir
     +                ,start,inproc)
        endif
        call yggen2(pushid,ivalnam(iadpro),gener,sizgen,ptgen,codgen
     +         ,typnam(iadpro),indir,start,inproc)
      endif
      call yggen2(goto,iretur,gener,sizgen,ptgen,codgen,adress,'*'
     +           ,start,inproc)
      return
   20 continue
c     [out_proc]
      if(codgen)print*,'[out_proc]'
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [out_proc]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      inproc=.false.
      return
   21 continue
c     [dcl_vide]
      if(codgen)print*,'[dcl_vide]'
      typdcl=vide
      return
   22 continue
c     [gestion_sur_boutons]
      call modif_menus(ptbut,.false.,.true.) ! modif du flag de gestion boutons/touches
      if(tracet.ne.0)then
        write(tracet,*)' boutons'
      endif
      return
   23 continue
c     [ecran_normal]
      call modif_menus(ptbut,.true.,.false.) ! modif du flag  ecran normal/ plein ecran
      call afiche(0)
      if(tracet.ne.0)then
        write(tracet,*)' normal'
      endif
      return
   24 continue
c     [hard_copy]
      call hardcopy(outfil,1)  ! hard-copy sur laser
      if(tracet.ne.0)then
        write(tracet,*)' hard_copy'
      endif
      return
   25 continue
c     [soft_copy]
      call soft_copy(0,buf)
      if(tracet.ne.0)then
        lbuf=longg(buf)
        lbuf=max(1,lbuf)
        write(tracet,*)' soft_copy ''',buf(1:lbuf),''''
      endif
      return
   26 continue
c     [rafraichir_fmark]
      call drwfen(fmark)
      call afffen(fmark)
      call savfen(1) ! sauve la fenetre marquee
      if(tracet.ne.0)then
        write(tracet,*)' refresh'
      endif
      return
   27 continue
c     [rafraichir_ecran]
      call afiche(0)
      if(tracet.ne.0)then
        write(tracet,*)' refresh screen'
      endif
      return
   28 continue
c     [pushxyz]
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de la fenetre
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de la fenetre
      call pushxyz(.false.,xxcp,yycp)
      return
   29 continue
c     [quid]
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de la fenetre
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de la fenetre
c      print*,' QUID: fenetre=',(f(k,fmark),k=1,4)
c      print*,'          xxcm=',xxcm,' yycm=',yycm
c     +      ,' xxcp=',xxcp,' yycp=',yycp
c      print*,'   pskxyz=',pskxyz
      if(dimfen(fmark).eq.3)then
        call pushxyz(.false.,xxcp,yycp)     !  la 2ieme designation
        call pushxyz(.false.,xxcp,yycp)     !  la 3ieme designation
        p0(1)=stkxyz(1,mxsktx)
        p0(2)=stkxyz(2,mxsktx)
        p0(3)=stkxyz(3,mxsktx)
      else
        call pushxyz(.false.,xxcp,yycp)     !  la 2ieme designation
        p0(1)=stkxyz(1,1)
        p0(2)=stkxyz(2,1)
        p0(3)=stkxyz(3,1)
      endif
      pskxyz=0
      pstktx=0
      call quid(p0,fmark)
      return
   30 continue
c     [vue_precedante]
      call resfen(-1)  ! restaure la fenetre precedente ==> fenetre marquee
c     mise a jour des curseur de visu3d
      call ini_visu3d(1)
c     re-affichage de la fenetre marquee
      call drwfen(fmark)
      call afffen(fmark)
      if(tracet.ne.0)then
        write(tracet,*)' previous'
      endif
      return
   31 continue
c     [vue_suivante]
      call resfen(1)  ! restaure la fenetre suivante ==> fenetre marquee
c     mise a jour des curseur de visu3d
      call ini_visu3d(1)
c     re-affichage de la fenetre marquee
      call drwfen(fmark)
      call afffen(fmark)
      if(tracet.ne.0)then
        write(tracet,*)' next'
      endif
      return
   32 continue
c     [exec_commande]
       if(ltext.gt.0)then
         if(tracet.ne.0)then
           write(tracet,*)' exec ''',text(1:ltext),''''
         endif
         exec_file='/tmp/print_file'
         call getunf(nfic,exec_file,' ')
         if(nfic.eq.0)then
           call instxt(outfil,'ERROR creation de '//exec_file)          #FR
c          call instxt(outfil,'ERROR creating '//exec_file)             #GB
           call afftxt(outfil)
           call dring
           return
         endif
         close(nfic,status='DELETE')
         i=longg(exec_file)
c         print*,'----"( ',text(1:ltext)//') > ',exec_file(1:i),'"----'
         call exec(' ( '//text(1:ltext)//' ) > '//exec_file(1:i))
         call ouvrir(nfic,exec_file(1:i),'FORMATTED,OLD',0,status)
         if(status.ne.0)then
           call instxt(outfil
     +        ,'ERROR reouverture de "'//exec_file(1:i)//'"')           #FR
c    +        ,'ERROR reopen of "'//exec_file(1:i)//'"')                #GB
           call afftxt(outfil)
           call dring
           return
         endif
1110     continue
         read(nfic,'(a)',end=1111,err=1111)buf
         call instxt(outfil,buf)
         goto 1110
1111     continue
         close(nfic)
         call afftxt(outfil)
         call exec('rm -f '//exec_file(1:i))
       endif
      return
   33 continue
c     [stereo]
      i=stereo(stere,ecart)
      if(i.ne.0)then
        call instxt(outfil,
     +            'Vous n''avez PAS DE STEREO SUR CETTE MACHINE')       #FR
c    +            'You have no STEREO ON THIS DEVICE')                  #GB
        call afftxt(outfil)
        call dring
        stere=.false.
        return
      elseif(alpha(fmark).eq.0.)then
        call instxt(outfil,'Pour voir en mode STEREO')                  #FR
c       call instxt(outfil,'To have STEREO mode')                       #GB
        call instxt(outfil,'il faut un angle de regard > 0 !.')         #FR
c       call instxt(outfil,'you need a aperture angle > 0 !.')          #GB
        call instxt(outfil,'Ce n''est pas le cas, donc PAS DE STEREO.') #FR
c       call instxt(outfil,'It is not the case, so NO STEREO.')         #GB
        call afftxt(outfil)
        stere=.false.
        call dring
        return
      elseif(dimfen(fmark).eq.2)then
        call instxt(outfil,'Pour voir en mode STEREO')                  #FR
c       call instxt(outfil,'To have STEREO mode')                       #GB
        call instxt(outfil,'il faut etre sur une fenetre 3D !.')        #FR
c       call instxt(outfil,'You need to be on a 3D window !.')          #GB
        call instxt(outfil,'Ce n''est pas le cas, donc PAS DE STEREO.') #FR
c       call instxt(outfil,'It is not the case, so NO STEREO.')         #GB
        call afftxt(outfil)
        stere=.false.
        call dring
        return
      endif
      stere=.not.stere
      if(stere)then  ! on n'etait pas en stereo
        call setitm(ptbut,'STEREO:\\OUI')
      else   ! on etait en stereo
        i=stereo(stere,ecart)   ! on passe en non stereo avant d'afficher
        call setitm(ptbut,'STEREO:\\NON')
        ecart=1.
      endif
c     efface l'ecran en noir
      call cleare(ptecran)
      if(tracet.ne.0)then
        if(stere)then
          write(tracet,*)' stereo 1'
        else
          write(tracet,*)' stereo 0'
        endif
      endif
      return
   34 continue
c     [push]
c      print*,'push ',xxcm,yycm,pxy,' en c.m.
c     conversion em % ecran
      xxc(pxy)= (xxcm-ecran(1))/(ecran(2)-ecran(1))   ! empile les coordonnees du clique en % de l'ecran
      yyc(pxy)= (yycm-ecran(3))/(ecran(4)-ecran(3))   ! empile les coordonnees du clique en % de l'ecran
c      print*,'push',xxc(pxy),yyc(pxy),' en %'
      pxy=mod(pxy+1,2) 
      return
   35 continue
c     [zoom_plus]
c     conversion en c.m.
      xx1=xxc(0)*(ecran(2)-ecran(1))+ecran(1)
      yy1=yyc(0)*(ecran(4)-ecran(3))+ecran(3)
      xx2=xxc(1)*(ecran(2)-ecran(1))+ecran(1)
      yy2=yyc(1)*(ecran(4)-ecran(3))+ecran(3)
      dx=f(2,fmark)-f(1,fmark)
      dy=f(4,fmark)-f(3,fmark)
      xxc(0)=(xx1-f(1,fmark))/dx   ! x  en relatif dans la fenetre
      xxc(1)=(xx2-f(1,fmark))/dx   ! x  en relatif dans la fenetre
      yyc(0)=(yy1-f(3,fmark))/dy   ! y  en relatif dans la fenetre
      yyc(1)=(yy2-f(3,fmark))/dy   ! y  en relatif dans la fenetre
      call getzop('+',.false.,fmark,xxc(0),yyc(0),xxc(1),yyc(1))
      if(tracet.ne.0)then
        write(tracet,*)' zoomp',fmark,','
     +   ,100.*xxc(0),',',100.*yyc(0),',',100.*xxc(1),',',100.*yyc(1)
      endif
      return
   36 continue
c     [zoom_moins]
c     conversion en c.m.
      xx1=xxc(0)*(ecran(2)-ecran(1))+ecran(1)
      yy1=yyc(0)*(ecran(4)-ecran(3))+ecran(3)
      xx2=xxc(1)*(ecran(2)-ecran(1))+ecran(1)
      yy2=yyc(1)*(ecran(4)-ecran(3))+ecran(3)
      dx=f(2,fmark)-f(1,fmark)
      dy=f(4,fmark)-f(3,fmark)
      xxc(0)=(xx1-f(1,fmark))/dx   ! x  en relatif dans la fenetre
      xxc(1)=(xx2-f(1,fmark))/dx   ! x  en relatif dans la fenetre
      yyc(0)=(yy1-f(3,fmark))/dy   ! y  en relatif dans la fenetre
      yyc(1)=(yy2-f(3,fmark))/dy   ! y  en relatif dans la fenetre
      call getzop('-',.false.,fmark,xxc(0),yyc(0),xxc(1),yyc(1))
      if(tracet.ne.0)then
        write(tracet,*)' zoomm',fmark,','
     +   ,100.*xxc(0),',',100.*yyc(0),',',100.*xxc(1),',',100.*yyc(1)
      endif
      return
   37 continue
c     [lister_obj]
      call lister_obj(outfil) ! liste des fichiers deja dans la fenetre
      if(tracet.ne.0)then
        write(tracet,*)' list_obj'
      endif
      return
   38 continue
c     [end_program]
      if(tracet.ne.0)then
        close (tracet)
        tracet=0
      endif
      call enddev(devic)
      stop 'FIN DU PROGRAMME' 
      return
   39 continue
c     [clique_fen]
c     conversion en cm.
      call clique_fen(xxc(mod(pxy+1,2))*(ecran(2)-ecran(1)) +ecran(1)
     +               ,yyc(mod(pxy+1,2))*(ecran(4)-ecran(3)) +ecran(3) )
      return
   40 continue
c     [pop]
      if(nlev.eq.0)then
        call instxt(outfil,
     +     'POP: Vous n''avez pas montre une fenetre!')                 #FR
c    +     'POP: You have not pick a window!')                          #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call pop_fen(.false.)  ! pop seulement, pas de marquage
      if(tracet.ne.0)then
        write(tracet,*)' pop',levl(1)
      endif
      return
   41 continue
c     [mark]
      if(nlev.eq.0)then
        call instxt(outfil,
     +     'MARK: Vous n''avez pas montre une fenetre!')                #FR
c    +     'MARK: You have not pick a window!')                         #GB
        call afftxt(outfil)
        call dring
        return
      endif
      i=stkfen(lev)
      call mark_fen(.false.,i) ! marquage seulement
      if(tracet.ne.0)then
        write(tracet,*)' mark',fmark
      endif
      return
   42 continue
c     [posit2_shell]
      call instxt(outfil,'SHELL: montrer le 2iem coin')                 #FR
c     call instxt(outfil,'SHELL: pick the 2nd conner')                  #GB
      call afftxt(outfil) 
      return
   43 continue
c     [shell]
      call creer_fen(0,xxc(0),yyc(0),xxc(1),yyc(1))
      if(tracet.ne.0)then
        write(tracet,*)' shell',stkfen(level),','
     +   ,nint(100.*xxc(0)),',',nint(100.*yyc(0)),','
     +   ,nint(100.*xxc(1)),',',nint(100.*yyc(1))
      endif
      return
   44 continue
c     [exit]
      if(nlev.eq.0)then
        call instxt(outfil,
     +     'EXIT: Vous n''avez pas montre une fenetre: recommencez!')   #FR
c    +     'EXIT: You have not pick a window: Retry!')                  #GB
        call afftxt(outfil)
        call dring
        return
      endif
      i=stkfen(lev)
      call exit_fen(i)
      if(tracet.ne.0)then
        write(tracet,*)' exit',i
      endif
      return
   45 continue
c     [posit2_move]
      call instxt(outfil,'MOVE: montrer la nouvelle position du coin')  #FR
c     call instxt(outfil,'MOVE: pick the new corner position')          #GB
      call afftxt(outfil)  
      return
   46 continue
c     [move]
      if(nlev.eq.0)then
        call instxt(outfil,
     +     'MOVE: Vous n''avez pas montre une fenetre: recommencez!')   #FR
c    +     'MOVE: You have not pick a window: Retry!')                  #GB
        call afftxt(outfil)
        call dring
        return
      endif
      i=stkfen(lev)
      call move_fen(i,xxc(pxy),yyc(pxy)
     +                         ,xxc(mod(pxy+1,2)),yyc(mod(pxy+1,2)))
      if(tracet.ne.0)then
        write(tracet,*)' grow ',i,','
     +  ,nint(100.*rf(1,i)),',',nint(100.*rf(3,i)),','
     +  ,nint(100.*rf(2,i)),',',nint(100.*rf(4,i))
      endif
      return
   47 continue
c     [posit2_grow]
      call instxt(outfil,'GROW: montrer la nouvelle position du coin')  #FR
c     call instxt(outfil,'GROW: pick the new corner position')          #GB
      call afftxt(outfil)  
      return
   48 continue
c     [grow]
      if(nlev.eq.0)then
        call instxt(outfil,
     +     'GROW: Vous n''avez pas montre une fenetre: Recommencez!')   #FR
c    +     'GROW: You have not pick a window: Retry!')                  #GB
        call afftxt(outfil)
        call dring
        return
      endif
      i=stkfen(lev)
      call grow_fen(i,xxc(pxy),yyc(pxy)
     +                  ,xxc(mod(pxy+1,2)),yyc(mod(pxy+1,2)))
      if(tracet.ne.0)then
        write(tracet,*)' grow ',i,','
     +  ,nint(100.*rf(1,i)),',',nint(100.*rf(3,i)),','
     +  ,nint(100.*rf(2,i)),',',nint(100.*rf(4,i))
      endif
      return
   49 continue
c     [conv_real]
      call ygconv(reel,gener,sizgen,ptgen,codgen,start,inproc) 
      return
   50 continue
c     [get_idgraph]
      if(codgen)print*,'      get_idgraph  typval=',typval
     +         ,' ptoper=',ptoper
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' GET_IDGRAPH:OVERFLOW DE PTOPER : CHANGER MXOPER='
     +        ,MXOPER
        stop 'Overflow Get_idgraph'
      endif
      oper(ptoper)=typval
      cparam(ptoper)=0
      expcst=.false.
      return
   51 continue
c     [fonction_graph]
      call yggen3(foncgraph,cparam(ptoper),oper(ptoper)
     +     ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      if(codgen)then
        print*,ptgen-2,' : ','[fonction_graph] ptoper= ',ptoper
        print*,ptgen-1,' : ','nombre de parametres',cparam(ptoper)
        print*,ptgen,' : ','numero de la fonction',oper(ptoper)
        if(ptcst.gt.0)print*,'  type=',typcst(ptcst),' ptcst=',ptcst
      endif
      ptcst=ptcst-cparam(ptoper)
      if(ptcst.lt.0)then
        print*,' UNDERFLOW DE PTCST  [fonction_graph]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [fonction_graph]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      return
   52 continue
c     [vrais_exp]
      vexp=.true.
      return
   53 continue
c     [conv_chaine]
      call ygconv(chaine,gener,sizgen,ptgen,codgen,start,inproc) 
      return
   54 continue
c     [push_typ_ident]
      if(codgen)then
        print*,' [push_typ_ident]  Token=',token,' sizden=',sizden
        print*,'             --> "',ident(1:sizden),'"'
        print*,' ptcst=',ptcst
      endif
      ptcst=ptcst+1
      if(ptcst.gt.mxoper)then
        print*,' PUSH_TYP_IDENT:OVERFLOW DE PTCST : CHANGER MXOPER='    #FR
c       print*,' PUSH_TYP_IDENT:OVERFLOW PTCST : CHANGE MXOPER='        #GB
     +        ,MXOPER
        stop 'Overflow  Push_typ_ident'
      endif
      call ygpshc(dble(token),entier,gener,sizgen,ptgen,rmem,mem,dmem
     +         ,sizmem,adrval,codgen,faux,start,inproc)
      typcst(ptcst)=entier
      return
   55 continue
c     [conv_int]
      call ygconv(entier,gener,sizgen,ptgen,codgen,start,inproc) 
      return
   56 continue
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
          call yggen2(pushad,ivalnam(iadr),gener,sizgen,ptgen,codgen
     +        ,typnam(iadr),indir,start,inproc)
        else
          call yggen2(pushad,adrgen(iadr),gener,sizgen,ptgen,codgen
     +              ,typnam(iadr),indir,start,inproc)
        endif
      else
        call yggen2(pushat,adrgen(iadr),gener,sizgen,ptgen,codgen
     +       ,typnam(iadr),indir,start,inproc)
      endif
      adegal=iadr
      return
   57 continue
c     [incr_ptcst]
      if(codgen)print*,'[incr_ptcst] ptcst=',ptcst
      ptcst=ptcst+1
      if(ptcst.gt.mxoper)then
        print*,' INCR_PTCST:OVERFLOW DE PTCST : CHANGER MXOPER=',MXOPER
        stop 'Overflow Incr_ptcst'
      endif
      if(iadpro.gt.0)then
        typcst(ptcst)=typnam(iadpro)
      else
        typcst(ptcst)=entier
      endif
      return
   58 continue
c     [conv_double]
      call ygconv(double,gener,sizgen,ptgen,codgen,start,inproc) 
      return
   59 continue
c     [conv_bool]
      call ygconv(bool,gener,sizgen,ptgen,codgen,start,inproc) 
      return
   60 continue
c     [init_for]
      if(codgen)print*,ptgen,' : ','[init_for]',' en ',ptgen+1
      ptfor=ptfor+1
      debfor(ptfor)=vide
      if(adrval.ge.sizmem-3)then
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
c       print*,'ERROR:NO MORE MEMORY!....'                              #GB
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
   61 continue
c     [for]
      if(codgen)print*,ptgen,' : ','[for]',' en ',ptgen+1
      adindx(ptfor)=adrgen(iadr)
      adiidx(ptfor)=iadr
      return
   62 continue
c     [for_print]
      if(codgen)print*,'[for_print]'
c     goto sur affectation
      call yggen2(goto,adaffe(ptfor),gener,sizgen,ptgen,codgen,adress
     +          ,' ',start,inproc)
c     adresse debut des objets a imprimes
      addeb(ptfor)=ptgen+1
      return
   63 continue
c     [affect_print]
      if(codgen)print*,'[affect_print]'
c     2 instructions nulles
      if(ptgen.ge.sizgen-2)then
        print*,'ERROR:PLUS DE PLACE POUR CODE GENERE!...'               #FR
c       print*,'ERROR:NO MORE MEMORY SPACE FOR GENERATED CODE!...'      #GB
        ptgen=sizgen+1
        return
      endif
      if(gener(1).eq.0.and. .not. inproc)then
         gener(1)=ptgen+1
         start=gener(1)
         print*,' affect_print:nouveau debut de execution=',gener(1)
      endif
      ptgen=ptgen+1
      gener(ptgen)=0
      ptgen=ptgen+1
      gener(ptgen)=0
      adaffe(ptfor)=ptgen+1
c     resout le goto indefini sur adaffe
      gener(addeb(ptfor)-1)=adaffe(ptfor)
      return
   64 continue
c     [back]
      if(codgen)print*,'[back]',ptgen
      ptgen=ptgen-1
      return
   65 continue
c     [fausse_exp]
      vexp=.false.
      return
   66 continue
c     [type_exp]
      if(vexp)then
c       c'est une expression vrais, on cree une dummy, on y met
c       sa valeur, et on passe son adresse
        adrval=adrval+1
        if(adrval.ge.sizmem-3)then
          print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                     #FR
c         print*,'ERROR:NO MORE MEMORY!....'                            #GB
          return
        endif
        if(typcst(ptcst).eq.double)then
          if(mod(adrval+1,2).eq.0)then
            adrval=adrval+1
          endif
        endif
        indir=' '
        call yggen2(ranger,adrval,gener,sizgen,ptgen,codgen
     +             ,typcst(ptcst),indir,start,inproc)
        call yggen2(pushad,adrval,gener,sizgen,ptgen,codgen
     +              ,typcst(ptcst),indir,start,inproc)
        if(typcst(ptcst).eq.double)then
          adrval=adrval+1
        endif
      else
c       c'est juste un nom, on passe son adresse et non sa valeur
        if(mod(abs(gener(ptgen-1)),1000).eq.pushid)then
          i=(abs(gener(ptgen-1))-pushid)/1000
          if(gener(ptgen-1).gt.0)then   ! si il n'y avait pas d'indirection
            gener(ptgen-1)=pushad+1000*abs(i)
          else                          ! si il y avait indirection
            gener(ptgen-1)=-(pushad+1000*abs(i))
          endif
          if(codgen)print*,ptgen-1,'--> PUSH_ADRESSE EN PLACE DU PUSHID'
     +           ,' type=',i
        elseif(mod(abs(gener(ptgen-1)),1000).eq.pushta)then
          i=(abs(gener(ptgen-1))-pushta)/1000
          if(gener(ptgen-1).gt.0)then   ! si il n'y avait pas d'indirection
            gener(ptgen-1)=pushat+1000*abs(i)
          else                          ! si il y avait indirection
            gener(ptgen-1)=-(pushat+1000*abs(i))
          endif
          if(codgen)print*,ptgen-1
     +          ,' --> PUSH_ADRESSE_TABLEAU EN PLACE DU PUSH_TABLEAU'
     +          ,' type=',i
        endif
      endif
      return
   67 continue
c     [updfor]
      if(codgen)print*,'[updfor]'
c     update de l'adresse de l'index de boucle
      adindx(ptfor)=adrgen(iadr)
      adiidx(ptfor)=iadr
      return
   68 continue
c     [adr_data]
      adegal=iadr
      indx=0
      repet=1
      return
   69 continue
c     [egal]
      if(expcst)then
        if(codgen)print*,'ptcst=',ptcst,' // ','[egal] '
     + ,' "',(name(refnam(adegal)+i-1),i=1,siznam(adegal)),'"'
     + ,' typ=',typnam(adegal)
        if(typnam(adegal).ne.chaine)then
          call ygpshc(const(ptcst),typcst(ptcst),gener,sizgen,ptgen
     +      ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
        endif
        expcst=.false.
      endif
c      if(typnam(adegal).ne.chaine)then
c      gener une convertion dans le type de la variable
       call ygconv(typnam(adegal),gener,sizgen,ptgen,codgen
     +            ,start,inproc)
c      endif
      call yggen1(egal,gener,sizgen,ptgen,codgen,typnam(adegal),' '
     +           ,start,inproc)
      if(codgen)print*,ptgen,' : [egal] ','adegal=',adegal
     +  ,' adrgen=',adrgen(adegal)
      ptcst=ptcst-1
      if(ptcst.lt.0)then
        print*,' UNDERFLOW DE PTCST  [egal]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      return
   70 continue
c     [until]
      if(codgen)print*,'[until]'
c     gener debut affectation de l'expression au until
      indir=' '
      call yggen2(pushad,aduntl(ptfor),gener,sizgen,ptgen,codgen
     +       ,typnam(adiidx(ptfor)),indir,start,inproc)
      return
   71 continue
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
            print*,'ERROR exp_non_const type parameter inconnu'         #FR
c           print*,'ERROR exp_non_const parameter type unknown'         #GB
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
            call ygpshc(const(i),typcst(i),gener,sizgen,ptgen
     +      ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          enddo
        endif
        expcst=.false.
      endif
      return
   72 continue
c     [step]
      if(codgen)print*,'[step]'
      indir=' '
c     gener la fin de l'affectation de l'expression a until
      call ygconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen
     +            ,start,inproc)
      call yggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +       ,indir,start,inproc)
c     debut step
      call yggen2(pushad,adstep(ptfor),gener,sizgen,ptgen,codgen
     +    ,typnam(adiidx(ptfor)),indir,start,inproc)
      return
   73 continue
c     [step1]
      if(codgen)print*,'[step1]'
      indir=' '
c     gener la fin de l'affectation de l'expression a until
      call ygconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen
     +           ,start,inproc)
      call yggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +        ,indir,start,inproc)
c     debut step1
      call yggen2(pushad,adstep(ptfor),gener,sizgen,ptgen,codgen,
     +        typnam(adiidx(ptfor)),indir,start,inproc)
      call ygpshc(1.d00,typnam(adiidx(ptfor)),gener,sizgen,ptgen
     +           ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      return
   74 continue
c     [do_for]
      if(codgen)print*,ptgen,' : ','[do_fort]',' en ',ptgen+1
      indir=' '
c       gener la fin de l'affectation du step
      call ygconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen
     +            ,start,inproc)
      call yggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +       ,indir,start,inproc)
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
      call yggen2(pushid,adindx(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir,start,inproc)
      call yggen2(pushid,aduntl(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir,start,inproc)
      call yggen2(pushid,adstep(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir,start,inproc)
      call yggen2(for,vide,gener,sizgen,ptgen,codgen,entier,' '
     +         ,start,inproc)
      return
   75 continue
c     [do_for_print]
      if(codgen)print*,'[do_for_print]'
c     goto debut des objets a imprimes
      call yggen2(goto,addeb(ptfor),gener,sizgen,ptgen,codgen,adress
     +          ,' ',start,inproc)
c     adresse fin
      adfin(ptfor)=ptgen+1
c     resout le goto sur adfin
      gener(adaffe(ptfor)-2)=goto +1000*adress
      gener(adaffe(ptfor)-1)=adfin(ptfor)
      return
   76 continue
c     [end_for]
12345 continue
      if(codgen)print*,ptgen,' : ','[end_for]',' en ',ptgen+1
c        gener  indx=indx+step
      if(ptfor.le.0)then
        print*,'ERROR: ENDDO D''UNE BOUCLE NON COMMENCEE'               #FR
c       print*,'ERROR: ENDDO OF A UNBEGINED LOOP'                       #GB
        nberr=nberr+1
        return
      endif
      indir=' '
      if(typnam(adiidx(ptfor)).lt.0)then
        indir='*'
      endif
      call yggen2(pushad,adindx(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir,start,inproc)
      call yggen2(pushid,adindx(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir,start,inproc)
      call yggen2(pushid,adstep(ptfor),gener,sizgen,ptgen,codgen
     +        ,typnam(adiidx(ptfor)),indir,start,inproc)
      call yggen1(add2,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +          ,' ',start,inproc)
      call ygconv(typnam(adiidx(ptfor)),gener,sizgen,ptgen,codgen
     +           ,start,inproc)
      call yggen1(egal,gener,sizgen,ptgen,codgen,typnam(adiidx(ptfor))
     +           ,' ',start,inproc)
c     gener goto debfor
      call yggen2(goto,debfor(ptfor),gener,sizgen,ptgen,codgen,adress
     +          ,' ',start,inproc)
c     resoudre ref au fin_for
      if(codgen)print*,'   en ',debfor(ptfor)+7,' on met: ',ptgen+1
      gener(debfor(ptfor)+7)=ptgen+1
      ptfor=ptfor-1
      return
   77 continue
c     [add_liste]
      if(codgen)print*,'[add_liste]'
      call yggen1(add_liste,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc)
      return
   78 continue
c     [vrais_exph]
      return
   79 continue
c     [flip_flop_code_generer]
      codgen=.not.codgen
      return
   80 continue
c     [flip_flop_listing]
      listing=.not.listing
      return
   81 continue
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
        print*,'#### ERROR: TROP D''IMBRICATIONS D''INCLUDE'            #FR
C       print*,'#### ERROR: TOO MANY IMBRICATIONS OF INCLUDE'           #GB
        nuetiq=98
        mem(1)=adrval
        gener(2)=ptgen
        nberr=nberr+1
        return
      endif
      i=0
      inquire(file=ident(1:sizden),exist=exst)
      if(.not. exst)then
        print*,'include: Fichier inexistant: "',ident(1:sizden),'"'     #FR
c       print*,'include: Unexistant FILE: "',ident(1:sizden),'"'        #GB
        goto 9401
      endif
      open(nuetiq,file=ident(1:sizden),form='formatted',err=9401
     & ,status='old',iostat=ist)
9402  continue
      mem(1)=adrval
      gener(2)=ptgen
      return
9401  continue
      if(i.lt.mxdirs)then
        i=i+1
        call ygpack(dir(i),l)
        print*,'include: On recherche en:"'                             #FR
c       print*,'include: We search at:"'                                #GB
     +          ,dir(i)(1:l)//ident(1:sizden),'"'
        open(nuetiq,file=dir(i)(1:l)//ident(1:sizden)
     +    ,form='formatted',err=9401,status='old',iostat=ist)
        goto 9402
      endif
      print*,'#########ERROR dans open de include: on ne fait rien'     #FR
C     print*,'#########ERROR while opening a include: we do nothing'    #GB
      print*,'############ sur etiquette logique:',nuetiq               #FR
C     print*,'############ on label:',nuetiq                            #GB
      print*,' status=',ist
      if(nuetiq.le.20)then
        nuetiq=oldetiq
      else
        nuetiq=nuetiq-1
      endif
      nberr=nberr+1
      return
   82 continue
c     [ref_avant_proc]
      if(codgen)print*,'[ref_avant_proc]'
      typden=proc
      call ygdcl(ident,sizden,typden,typnam,name,refnam,
     & siznam,nbname,nbcara,iadr,valid,adrgen)
      iadpro=iadr
      adrgen(iadpro)=vide
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' REF_AVANT_PROC:OVERFLOW DE PTOPER : CHANGER MXOPER='   #FR
c       print*,' REF_AVANT_PROC:OVERFLOW OF PTOPER : CHANGE  MXOPER='   #GB
     +        ,MXOPER
        stop 'Overflow Ref_avant_proc'
      endif
      oper(ptoper)=iadpro
      cparam(ptoper)=0
      ptdesc=ptdesc+1
      descri(ptdesc)=0
      valid(iadpro)=ptdesc
c     pour pointeur sur descri sur adresse param formel
      ptdesc=ptdesc+1
      descri(ptdesc)=vide
      return
   83 continue
c     [external]
c     pour dire que le nombre de parametres est inconnu
      descri(valid(iadpro))=-1
c     adresse memoire de la valeur de la function
c     si function ivalnam=adresse de la valeur de la fonction
      adrval=adrval+1
      if(adrval.ge.sizmem-3)then
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
c       print*,'ERROR:NO MORE MEMORY!....'                              #GB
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
   84 continue
c     [data_rep]
      repet=rval
      if(codgen)print*,'  [data_rep] ',repet
      return
   85 continue
c     [data_num]
      do i=1,repet
        if(typnam(adegal).eq.entier)then
          mem(adrgen(adegal)+indx)=rval
        elseif(typnam(adegal).eq.reel)then
          rmem(adrgen(adegal)+indx)=rval
        elseif(typnam(adegal).eq.double)then
          dmem((adrgen(adegal)+indx)/2+1)=rval
        elseif(typnam(adegal).eq.bool)then
          mem(adrgen(adegal)+indx)=rval
        else
          print*,'ERROR type inconnu dans data',typnam(adegal)
          nberr=nberr+1
        endif
        indx=indx+1
      enddo
      repet=1
      return
   86 continue
c     [data_numn]
      do i=1,repet
        if(typnam(adegal).eq.entier)then
          mem(adrgen(adegal)+indx)=-rval
        elseif(typnam(adegal).eq.reel)then
          rmem(adrgen(adegal)+indx)=-rval
        elseif(typnam(adegal).eq.double)then
          dmem((adrgen(adegal)+indx)/2+1)=-rval
        elseif(typnam(adegal).eq.bool)then
          mem(adrgen(adegal)+indx)=-rval
        else
          print*,'ERROR type inconnu dans data negative',typnam(adegal)
          nberr=nberr+1
        endif
        indx=indx+1
      enddo
      repet=1
      return
   87 continue
c     [data_string]
      n=descri(valid(adegal))
      k=mem(adrgen(adegal))
      if(codgen)then
        print*,' [data_string]  repet=',repet,' k=',k
        print*,' ident=',ident(1:sizden)
        print*,'   indx=',indx,' nb indices=',n
      endif
      do ii=1,repet
        do i=1,min(sizden,k)
          l=adrgen(adegal)+indx*k+i
          mem(l)=ichar(ident(i:i))
          if(codgen)then
           print*,'    data string=',l,' : carac="',char(mem(l)),'"'
          endif
        enddo
        indx=indx+1
      enddo
      repet=1
      return
   88 continue
c     <if_parameter>
      if(    typnam(iadr).eq.pentier
     +   .or.typnam(iadr).eq.preel
     +   .or.typnam(iadr).eq.pdouble
     +   .or.typnam(iadr).eq.pbool)then
        yg=.true.
      else
        yg=.false.
      endif
      return
   89 continue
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
   90 continue
c     [string]
c     adresse de la string
      if(codgen)print*,'[string] ptcst=',ptcst,' adrval=',adrval
      adrval=adrval+1
      iad=adrval
      if(adrval.ge.sizmem-1-sizden-1)then
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
c       print*,'ERROR:NO MORE MEMORY!....'                              #GB
        nberr=nberr+1
        return
      endif
      mem(iad)=sizden
      ptcst=ptcst+1
      if(ptcst.gt.mxoper)then
        print*,' STRING:OVERFLOW DE PTCST : CHANGE MXOPER=',MXOPER
        stop 'Overflow String'
      endif
      if(expcst)then
        const(ptcst)=iad
      endif
      typcst(ptcst)=chaine
      do i=1,sizden
        adrval=adrval+1
        mem(adrval)=ichar(ident(i:i))
        if(codgen)print*,'    mem=',adrval,' : carac='''
     +                  ,char(mem(adrval)),''''
      enddo
c     extrema de la string
      call ygpshc(1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      call ygpshc(dble(sizden),entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
c      call ygpshc(0.d00,entier,gener,sizgen,ptgen
c     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
c      call ygpshc(-1.d00,entier,gener,sizgen,ptgen
c     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      indir=' '
      call yggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir
     +           ,start,inproc)
c     on empile la string (son adresse)
      call yggen2(pushad,iad,gener,sizgen,ptgen,codgen,chaine,indir
     +            ,start,inproc)
      if(codgen)print*,ptgen,' : nombre de caracteres=',mem(iad)
      return
   91 continue
c     [nam_proc]
      if(codgen)print*,'[nam_proc]'
      iadpro=iadr
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' NAM_PROC:OVERFLOW DE PTOPER : CHANGER MXOPER=',MXOPER  #FR
c       print*,' NAM_PROC:OVERFLOW OF PTOPER : CHANGE  MXOPER=',MXOPER  #GB
        stop 'Overflow Nam_proc'
      endif
      oper(ptoper)=iadpro
      cparam(ptoper)=0
      return
   92 continue
c     [call]
      iadpro=oper(ptoper)
      if(codgen)print*,'[call] nbparam=',cparam(ptoper),' adresse='
     &                 ,adrgen(iadpro)
      if(codgen)print*,'nombre para declares:'
     &                ,descri(valid(iadpro))
c     empile nombre de param effectifs (nombre entier)
      call ygpshc(dble(cparam(ptoper)),entier,gener,sizgen,ptgen
     +    ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      if(adrgen(iadpro).gt.vide)then
        call yggen2(call,adrgen(iadpro),gener,sizgen,ptgen,codgen,adress
     +              ,' ',start,inproc)
        if(descri(valid(iadpro)).ge.0)then
          if(descri(valid(iadpro)).ne.cparam(ptoper))then
             print*,'#########ERROR DE NOMBRE DE PARAMETRES'            #FR
             print*,'NOMBRE DE PARAMETRES EFFECTIFS=',cparam(ptoper)    #FR
     +           ,' DIFFERENT'                                          #FR
             print*,'DU NOMBRE DE PARAMETRES DECLARES='                 #FR
c            print*,'#########ERROR WRONG NUMBER OF PARAMETERS'         #GB
c            print*,'NUMBER OF EFFECTIVS PARAMETERS=',cparam(ptoper)    #GB
c    +           ,' DIFFERENT '                                         #GB
c            print*,'FROM THE NUMBER OF DECLARED PARAMETERS='           #GB
     +           ,descri(valid(iadpro))
            nberr=nberr+1
          endif
        else
          descri(valid(iadpro))=cparam(ptoper)
          adrgen(iadpro)=-ptgen
        endif
      else
c       call sur proc non encore definie, on chaine les call en negatif
        call yggen2(call,adrgen(iadpro),gener,sizgen,ptgen,codgen,adress
     +              ,' ',start,inproc)
        adrgen(iadpro)=-ptgen
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [call]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      return
   93 continue
c     [init_fortran]
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' INIT_FORTRAN:OVERFLOW DE PTOPER : CHANGER MXOPER='
     +        ,MXOPER
        stop 'Overflow  Init_fortran'
      endif
      oper(ptoper)=ftn
      cparam(ptoper)=0
      return
   94 continue
c     [fortran]
      iadpro=oper(ptoper)
      if(codgen)print*,'[fortran] nbparam=',cparam(ptoper)
c     empile nombre de param effectifs (nombre entier)
      call ygpshc(dble(cparam(ptoper)),entier,gener,sizgen,ptgen
     +     ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      call yggen1(ftn,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [fortran]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      return
   95 continue
c     [in_common]
      if(codgen)print*,'[in_common]'
      fcomon=.true.
      typdcl=vide
      return
   96 continue
c     [out_common]
      if(codgen)print*,'[out_common]'
      fcomon=.false.
      return
   97 continue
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
     +  .or.typnam(iadr).eq.fdynamique
     +  .or.typnam(iadr).eq.fchaine
     +)then
c       external function
        if(abs(typden).eq.entier)then
          typnam(iadr)=fentier
        elseif(abs(typden).eq.reel)then
          typnam(iadr)=freel
        elseif(abs(typden).eq.double)then
          typnam(iadr)=fdouble
        elseif(abs(typden).eq.dynamique)then
          typnam(iadr)=fdynamique
        elseif(abs(typden).eq.chaine)then
          typnam(iadr)=fchaine
          fncara(iadr)=nbcarac
          adrval=adrval+1
          ivalnam(iadr)=adrval
          if(adrval.ge.sizmem-1-fncara(iadr)-1)then
            print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                   #FR
c           print*,'ERROR:NO MORE MEMORY!....'                          #GB
            nberr=nberr+1
            return
          endif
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
        if(extern(iadr).eq.0.and.typnam(iadr).ne.dynamique)then
          print*,'######## warning identificateur deja declare'         #FR
c         print*,'######## warning identificator still declare'         #GB
          goto 9998
        endif
        if(typdcl.gt.0)typnam(iadr)=typdcl
      endif
      return
   98 continue
c     [fin_dcl_dyna]
      if(codgen)then
        print*,' iadara=',iadara,' typnam=',typnam(iadara)
      endif
      if(adrval.ge.sizmem-2)then
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
c       print*,'ERROR:NO MORE MEMORY!....'                              #GB
        nberr=nberr+1
        return
      endif
      adrval=adrval+1
      adrgen(iadara)=adrval  ! adresse pointeur sur tableau
      mem(adrval)=-1
      descri(valid(iadara))=2*cparam(ptoper)  ! nombre d'indices
      do i=1,descri(valid(iadara)),2
        descri(valid(iadara)+i)=1    ! borne mini
        descri(valid(iadara)+i+1)=1  ! borne maxi
        if(codgen)then
          print*,'      ',i,' borne inf=',descri(valid(iadara)+i)
     +                   ,' : borne sup=',descri(valid(iadara)+i+1)
        endif
      enddo
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [fin_dcl_dyna]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(codgen)then
        is=-1
        print*,'[fin_dcl_dyna]  "'
     + ,(name(refnam(iadara)+i-1),i=1,siznam(iadara)),'"'
     + ,' array de ',is,' elements entre: ',adrgen(iadara),' et ',adrval
     + ,' nb indices',descri(valid(iadara)),' / 2'
     + ,' typ=',typnam(iadara)
      endif
      return
   99 continue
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
            print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                   #FR
c           print*,'ERROR:NO MORE MEMORY!....'                          #GB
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
        yg=.true.
      else
        yg=.false.
      endif
      return
  100 continue
c     [re_dcl_chaine]
        ivalnam(iadr)=rval
      return
  101 continue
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
              call ygpshc(const(i),typcst(i),gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
            enddo
          endif
          expcst=.false.
        endif
c       adresse de la valeur de la borne
        adrval=adrval+1
        if(adrval.ge.sizmem-1)then
          print*,'ERROR:PLUS DE PLACE MEMOIRE!....'
          nberr=nberr+1
          return
        endif
        ptdesc=ptdesc+1
        descri(ptdesc)=adrval
c       gener le code pour mettre la valeur de la borne dans adrval et
c       garder l'adresse en pile
        if(codgen)print*,'[borne] formelle en adrval'
        indir=' '
        call yggen2(ranger,adrval,gener,sizgen,ptgen,codgen,entier
     +               ,indir,start,inproc)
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
            print*,'####### ERROR on attendait un nombre pour la borne' #FR
C           print*,'####### ERROR we expected a number for the limits'  #GB
            nberr=nberr+1
            goto 9998
          endif
        endif
      endif
      return
  102 continue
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
          print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                     #FR
C         print*,'ERROR:NO MORE MEMORY!....'                            #GB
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
  103 continue
c     [dcl_real]
      if(codgen)print*,'[dcl_real]'
      typdcl=reel
      return
  104 continue
c     [dcl_intg]
      if(codgen)print*,'[dcl_entier]'
      typdcl=entier
      return
  105 continue
c     [dcl_char]
      if(codgen)print*,'[dcl_chaine]'
      typdcl=chaine
      nbcarac=0
      return
  106 continue
c     [nbcarac]
      if(codgen)print*,'[nbcarac]',ival,rval
      nbcarac=rval
      return
  107 continue
c     [dcl_double]
      if(codgen)print*,'[dcl_double]'
      typdcl=double
      return
  108 continue
c     [dclsp]
      if(codgen)print*,'[dclsp]',typdcl,rval
      if(typdcl.eq.reel.and.rval.eq.8.d00)then
        typdcl=double
      elseif(typdcl.eq.reel.and.rval.eq.4.d00)then
      else
        print*,'######## warning: declaration speciale non interpretee'
      endif
      return
  109 continue
c     [dcl_dyna]
      if(codgen)print*,'[dcl_dyna]'
      typdcl=dynamique
      return
  110 continue
c     [push_id_dyn]
      if(codgen)then
        print*,' iadr=',iadr,' typnam=',typnam(iadr)
     +        ,' adrgen=',adrgen(iadr)
      endif
      if(typnam(iadr).ne.dynamique)then
        print*,'ERROR: push_id_dyn: objet non DYNAMIQUE'
        print*,' iadr=',iadr,' typnam=',typnam(iadr)
     +        ,' adrgen=',adrgen(iadr)
        return
      endif
c    empile  adresse pointeur sur tableau
      indir=' '
      call yggen2(pushid,adrgen(iadr)
     +         ,gener,sizgen,ptgen,codgen,adress,indir,start,inproc)
      return
  111 continue
c     [fin_free]
      oper(ptoper)=valmotcle('free')
      cparam(ptoper)=1
      call yggen3(foncgraph,cparam(ptoper),oper(ptoper)
     +     ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [fin_free]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      return
  112 continue
c     [fin_new_dyna]
      if(codgen)then
        print*,' iadara=',iadara,' typnam=',typnam(iadara)
      endif
      if(cparam(ptoper).ne.descri(valid(iadara))/2)then
        print*,'ERROR:NEW: Nombre d''indices differents entre celui'
        print*,'declare:',descri(valid(iadara))/2,' et celui du NEW'
     +        ,cparam(ptoper)
      endif
      indir=' '
      call yggen2(pushid,adrgen(iadara),gener,sizgen,ptgen,codgen
     +       ,adress,indir,start,inproc)
      oper(ptoper)=valmotcle('new')
      cparam(ptoper)=cparam(ptoper)+1
      call yggen3(foncgraph,cparam(ptoper),oper(ptoper)
     +     ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      if(codgen)then
        print*,ptgen-2,' : ','[fonction_interne] '
        print*,ptgen-1,' : ','nombre de parametres',cparam(ptoper)
        print*,ptgen,' : ','numero de la fonction',oper(ptoper)
        print*,'     nombre d''indices du tableau:',cparam(ptoper)-1
        if(ptcst.gt.0)print*,'  type=',typcst(ptcst),' ptcst=',ptcst
        print*,'     adresse du pointeur:',adrval
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [fin_new_dyna]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(codgen)then
        is=-1
        print*,'[fin_dcl_dyna]  "'
     + ,(name(refnam(iadara)+i-1),i=1,siznam(iadara)),'"'
     + ,' array de ',is,' elements entre: ',adrgen(iadara),' et ',adrval
     + ,' nb indices',descri(valid(iadara)),' / 2'
     + ,' typ=',typnam(iadara)
      endif
      return
  113 continue
c     [full_chaine]
      if(codgen)print*,'[full_chaine]   i:',ivalnam(iadr)
      indir=' '
      if(abs(typnam(iadr)).eq.chaine.or.abs(typnam(iadr)).eq.fchaine)
     +then
        if(typnam(iadr).lt.0)then
c         variable formelle
          call ygpshc(0.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          call ygpshc(-1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          call yggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir
     +               ,start,inproc)
        else
cx          call ygpshc(1.d00,entier,gener,sizgen,ptgen
cx     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
cx          call ygpshc(dble(ivalnam(iadr)),entier,gener,sizgen,ptgen
cx     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux)
          call ygpshc(0.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          call ygpshc(-1.d00,entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
          call yggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir
     +               ,start,inproc)
        endif
      endif
      return
  114 continue
c     [ref_array]
      ptrfar=ptrfar+1
      refara(ptrfar)=iadr
      nbindi(ptrfar)=0
      return
  115 continue
c     [fin_ref_array]
      iadr=refara(ptrfar)
      if(codgen)print*,'[fin_ref_array]',iadr,nbindi(ptrfar)
c     on gueule si le nombre d'indices declares est different du nombre
c     d'indices utilises, sauf si ce dernier est nul
      if(    nbindi(ptrfar).ne.descri(valid(iadr))/2
     &  .and.nbindi(ptrfar).ne.0)then
        print*,'#########ERROR DE NOMBRE D"INDICES'                     #FR
c       print*,'#########ERROR WRONG NUMBER OF INDICES'                 #GB
        print*,'NOMBRE D''INDICES DECLARES:'                            #FR
c       print*,'NUMBER OF DECLARED INDICES:'                            #GB
     +            ,descri(valid(iadr))/2
        print*,'NOMBRE D''INDICES POUR LA REFERENCE:'                   #FR
C       print*,'NUMBER OF INDICES FOR THE REFERENCE:'                   #GB
     +            ,nbindi(ptrfar)
        print*,'"',(name(refnam(iadr)+i-1),i=1,siznam(iadr)),'"'
        nberr=nberr+1
      endif
c     genere la mise en pile des extremas
      indir=' '
      do i=1,nbindi(ptrfar)*2
        if(typnam(iadr).lt.0)then
c         parametre formel, on ne connait que les adresses des extremas
         call yggen2(pushid,descri(valid(iadr)+i),gener,sizgen,ptgen
     +        ,codgen,entier,indir,start,inproc)
        else
c         variable normale, on connait la valeur des extremas
          call ygpshc(dble(descri(valid(iadr)+i)),entier
     +     ,gener,sizgen,ptgen,rmem,mem,dmem,sizmem,adrval,codgen,faux
     +     ,start,inproc)
        endif
      enddo
c     genere calcul adresse element tableau, nombre d''indices
      if(nbindi(ptrfar).eq.0)then
        if(codgen)then
          print*,'variable scalaire de type',typnam(iadr)
     +          ,'   "',ygtype(typnam(iadr)),'"'
        endif
      else
c       tableau   on sauve l'adresse de generation de l'offset
        adoffs=ptgen+1
        if(codgen)then
          print*,'tableau variable d''adresse',adrgen(iadr)
     +          ,' on genere offset'
          print*,' de type',typnam(iadr),'   "',ygtype(typnam(iadr)),'"'
        endif
        indir=' '
        if(typnam(iadr).lt.0)then
          indir='*'
        endif
        call yggen3(offset,nbindi(ptrfar),adrgen(iadr),gener,sizgen
     +            ,ptgen,codgen,typnam(iadr),indir,start,inproc)
        indir=' '
      endif
      ptrfar=ptrfar-1
      return
  116 continue
c     [substr2]
      if(codgen)print*,'[substr2]  i:j'
      indir=' '
      call yggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir
     +           ,start,inproc)
      return
  117 continue
c     [substr1]
      if(codgen)print*,'[substr1]   i:',ivalnam(iadr)
      call ygpshc(dble(ivalnam(iadr)),entier,gener,sizgen,ptgen
     +         ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      indir=' '
      call yggen1(substr,gener,sizgen,ptgen,codgen,chaine,indir
     +           ,start,inproc)
      return
  118 continue
c     [add_indice]
      nbindi(ptrfar)=nbindi(ptrfar)+1
      return
  119 continue
c     [help]
      print*,'HELP DU MOT_CLE  "',ident(1:sizden),'"'
      call help1(ident(1:sizden))
      return
  120 continue
c     [help0]
      print*,
     +'<<<<<<<<<<<<<<<<<<<<<<<<< HELP TOTAL >>>>>>>>>>>>>>>>>>>>>>>>>>'
      call help1(' ')
      return
  121 continue
c     [trace]
      if(codgen)print*,'[trace]  "',ident(1:sizden),'"'
c     trace de ce que l'on tape sur la console
      call trace(ident(1:sizden),tracet)
      mem(1)=adrval
      gener(2)=ptgen
      return
  122 continue
c     [wait]
      if(codgen)print*,'[wait]'
      call yggen1(wait,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +           ,start,inproc)
      return
  123 continue
c     [pause]
      if(codgen)print*,'[pause]'
      call yggen2(pause,cparam(ptoper)
     +           ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)  
      return
  124 continue
c     [stop]
      if(codgen)print*,'[stop]'
      if(ptoper.eq.0)then
        call yggen2(stop,0,gener,sizgen,ptgen,codgen,entier,' '
     +              ,start,inproc)
      else
        call yggen2(stop,cparam(ptoper)
     +     ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      endif
      return
  125 continue
c     [end]
      if(codgen)print*,ptgen,' : ','[end] nuetiq= ',nuetiq
      call yggen1(stop,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc)
      if(nuetiq.gt.consol)then
        print*,'attention: end dans un include; imbrication='
     &                       ,nuetiq-20+1
        print*,'adresse de depart:',gener(1)
      endif
      if(gener(1).eq.0)then
        print*,'ATTENTION: PAS ENCORE D''ADRESSE DE DEPART'             #FR
c       print*,'WARNING: NOT YET DEFINED START ADRESS'                  #GB
        print*,'Code non executable.....'                               #FR
c       print*,'No executable code.....'                                #GB
      endif
      print*,'FIN DE LA COMPILATION!....'
      if(adrval.ge.sizmem-1)then
        print*,'ERROR:PLUS DE PLACE MEMOIRE!....'                       #FR
c       print*,'ERROR:NO MORE MEMORY!....'                              #GB
        nberr=nberr+1
        adrval=sizmem+1
      endif
      if(nberr.ne.0)then
        print*,'NOMBRE D''ERREUR(S):',nberr                             #FR
c       print*,'NUMBER OF ERROR(S):',nberr                              #GB
      endif
      if(nbudef.ne.0)then
        print*,'NOMBRE D''OBJET(S) NON DECLARE(S):',nbudef              #FR
c       print*,'NUMBER OF UNDECLARED OBJECT(S):',nbudef                 #GB
      endif
      if(nbudef.ne.0.or.nberr.ne.0)then
        print*,'CODE NON EXECUTABLE'                                    #FR
c       print*,'NO EXECUTABLE CODE'                                     #GB
        gener(1)=-abs(gener(1))
      endif
      mem(1)=adrval
      gener(2)=ptgen
      print*,'taille du code genere:',gener(2)                          #FR
c     print*,'size of the generated code:',gener(2)                     #GB
      print*,'taille memoire necessaire pour execution:',mem(1)         #FR
c     print*,'memory size for execution:',mem(1)                        #GB
      print*,'adresse de depart:',gener(1)                              #FR
c     print*,'start adress:',gener(1)                                   #GB
      if(ptif.ne.0)then
        print*,'ERROR: END DANS UN "IF" NON FERME',ptif                 #FR
c       print*,'ERROR: END IN A UNTERMINATED "IF" ',ptif                #GB
        nberr=nberr+1
      endif
      if(ptfor.ne.0)then
        print*,'ERROR: END DANS UN "FOR" NON FERME',ptfor               #FR
c       print*,'ERROR: END IN A UNTERMINATED "FOR"',ptfor               #GB
        nberr=nberr+1
      endif
      if(codgen)then
        print*,'.................... impression du code genere.........'
        mem(1)=adrval
        gener(2)=ptgen
        call ygdbug(gener,sizgen,mem,rmem,dmem,sizmem)
      endif
      return
  126 continue
c     [raz]
      mem(1)=mem1
      gener(1)=0
      gener(2)=2
      ptgen=gener(2)
      adrval=mem(1)
      ptstk=0
      ptoper=0
c      ptbuf=80
      yg=.true.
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
      call ygpshc(6.d00,entier,gener,sizgen,ptgen
     +    ,rmem,mem,dmem,sizmem,adrval,codgen,vrais,start,inproc)
c      if(infile.eq.oui)then
c        infile=non
c        outfil=ptout
c        return
c      endif
      return
  127 continue
c     [stopp]
      if(codgen)print*,'[stopp]'
      call yggen2(stop,0,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc) 
      return
  128 continue
c     [deb_parameter]
      fparameter=.true.
      return
  129 continue
c     [fin_parameter]
      fparameter=.false.
      return
  130 continue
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
        print*,'ERROR adr_param type inconnu',typnam(iadr),iadr
        nberr=nberr+1
      endif
      return
  131 continue
c     [dcl_label]
      if(codgen)print*,ptgen,' : ','[dcl_label]'
      typden=label
      write(ident,'(i5)')ival
      sizden=5
      i=ygtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.vrais)then
c       [resoudre_label]
        if(valid(iadr).eq.vide)then
          print*,'##########ERROR , label deja declare'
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
        call ygdcl(ident,sizden,typden,typnam,name,refnam,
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
  132 continue
c     [goto]
      if(codgen)print*,ptgen,' : ','[goto]'
      write(ident,'(i5)')ival
      sizden=5
      i=ygtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call ygdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call yggen2(goto,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ',start,inproc)
        valid(iadr)=ptgen
      else
        call yggen2(goto,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ',start,inproc)
      endif
      return
  133 continue
c     [ini_goto]
      if(codgen)print*,ptgen,' : ','[ini_goto]'
      ptoper=0
      return
  134 continue
c     [add_goto]
      if(codgen)print*,ptgen,' : ','[add_goto]'
      write(ident,'(i5)')ival
      sizden=5
      i=ygtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call ygdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      indir=' '
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call yggen2(pushid,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,indir,start,inproc)
        valid(iadr)=ptgen
      else
        call yggen2(pushid,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,indir,start,inproc)
      endif
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' ADD_GOTO:OVERFLOW DE PTOPER : CHANGER MXOPER=',MXOPER
        stop 'Overflow Add_goto'
      endif
      return
  135 continue
c     [goto_index]
      if(codgen)print*,ptgen,' : ','[goto_index]',ptoper
      call yggen2(gotoid,ptoper,gener,sizgen,ptgen,codgen,entier,' '
     +            ,start,inproc)
      return
  136 continue
c     [set_io_etiq6]
      call ygpshc(6.d00,entier,gener,sizgen,ptgen
     +        ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
      call yggen1(io,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      return
  137 continue
c     [push_constante]
      ptcst=ptcst+1
      if(ptcst.gt.mxoper)then
        print*,' PUSH_CONSTANTE:OVERFLOW DE PTCST : CHANGER MXOPER='
     +         ,MXOPER
        stop 'Overflow Push_constante'
      endif
      if(expcst)then
        const(ptcst)=rval
        if(codgen)print*,'ptcst=',ptcst,' // ','[push_constante] ',rval
     +    ,' typ=',typval,'  "',ident(1:sizden),'"'
      else
        call ygpshc(rval,typval,gener,sizgen,ptgen,rmem,mem,dmem,sizmem
     +         ,adrval,codgen,faux,start,inproc)
      endif
      typcst(ptcst)=typval
      return
  138 continue
c     [push_id]
      if(codgen)then
         print*,'ptcst=',ptcst,' // [push_id] ',adrgen(iadr)
     +   ,' typnam=',typnam(iadr)
         print*,'   adoffs=',adoffs,' ptgen=',ptgen,' iadr=',iadr
      endif
      indir=' '
      if(typnam(iadr).lt.0)then
       indir='*'
      endif
c     teste si est precede par offset
      if(adoffs.eq.ptgen-2)then
        call yggen2(pushta,adrgen(iadr),gener,sizgen,ptgen,codgen
     +         ,typnam(iadr),indir,start,inproc)
      else
        call yggen2(pushid,adrgen(iadr),gener,sizgen,ptgen,codgen
     +           ,typnam(iadr),indir,start,inproc)
      endif
      if(codgen)
     +print*,'   name="',(name(refnam(iadr)+i-1),i=1,siznam(iadr)),'"'
      ptcst=ptcst+1
      if(ptcst.gt.mxoper)then
        print*,' PUSH_ID:OVERFLOW DE PTCST : CHANGER MXOPER=',MXOPER
        stop 'Overflow Push_id'
      endif
      typcst(ptcst)=typnam(iadr)
      return
  139 continue
c     [set_io]
      call yggen1(io,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
      return
  140 continue
c     [goto_err_io]
      if(codgen)print*,ptgen,' : ','[goto_err_io]'
      write(ident,'(i5)')ival
      sizden=5
      i=ygtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call ygdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call yggen2(ioerr,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ',start,inproc)
        valid(iadr)=ptgen
      else
        call yggen2(ioerr,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ',start,inproc)
      endif
      return
  141 continue
c     [goto_end_io]
      if(codgen)then
         print*,ptgen,' : ','[goto_end_io]'
         print*,'   ival=',ival
      endif
      write(ident,'(i5)')ival
      sizden=5
      i=ygtnam(ident,sizden,name,refnam,siznam,nbname,nbcara,iadr)
      if(i.eq.faux)then
c       ref_avant_label
        typden=label
        call ygdcl(ident,sizden,typden,typnam,name,refnam,
     &  siznam,nbname,nbcara,iadr,valid,adrgen)
      endif
      if(adrgen(iadr).eq.vide)then
c       chainage des goto sur valid
        call yggen2(ioend,valid(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ',start,inproc)
        valid(iadr)=ptgen
      else
        call yggen2(ioend,adrgen(iadr),gener,sizgen,ptgen,codgen,adress
     +           ,' ',start,inproc)
      endif
      return
  142 continue
c     [close]
      if(codgen)print*,'[close]'
      call yggen1(close,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc)
      return
  143 continue
c     [open]
      if(codgen)print*,'[open]'
      call yggen1(open,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc)
      return
  144 continue
c     [inquire]
      if(codgen)print*,'[inquire]    cparam',cparam(ptoper)
     +                             ,' ptoper',ptoper
      call yggen2(inquire,cparam(ptoper)
     +           ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)  
      return
  145 continue
c     [add_idgraph]
      if(codgen)print*,'      add_idgraph  typval=',typval
      rval=typval
      ival=typval
      typval=entier
      call ygpshc(rval,typval,gener,sizgen,ptgen,rmem,mem,dmem,sizmem
     +         ,adrval,codgen,faux,start,inproc)
      return
  146 continue
c     [read_buf]
      if(codgen)print*,'[read_buf]'
      call yggen1(readbf,gener,sizgen,ptgen,codgen,entier,' '
     +            ,start,inproc)
      return
  147 continue
c     [read]
      if(codgen)print*,'[read]'
      call yggen1(read,gener,sizgen,ptgen,codgen,typnam(adegal),' '
     +           ,start,inproc)
      return
  148 continue
c     [flush]
      if(codgen)print*,'[flush]'
      call yggen1(flush,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc)
      return
  149 continue
c     [print]
      if(codgen)print*,'[print]'
      call yggen1(print,gener,sizgen,ptgen,codgen,entier,' '
     +           ,start,inproc)
      return
  150 continue
c     [if]
      ptif=ptif+1
      finif(ptif)=vide
      alors(ptif)=vide
      debif(ptif)=ptgen+1  ! cas du do while
      return
  151 continue
c     [then]
c     [if_not_goto]
      call yggen2(ifnogo,vide,gener,sizgen,ptgen,codgen,adress,' '
     +            ,start,inproc)
c     on met vide car on ne sait pas ou est la fin des instructions du t
c     sauve adresse du ifnogo
      alors(ptif)=ptgen
      if(codgen)print*,ptgen-1,' : ','[if_not_goto]',' en ',ptgen
      return
  152 continue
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
  153 continue
c     [elseif]
      call yggen2(goto,finif(ptif),gener,sizgen,ptgen,codgen,adress,' '
     +           ,start,inproc)
c     chainage a l'envers des alternatives else ou elseif sur la fin du
      finif(ptif)=ptgen
      gener(alors(ptif))=ptgen+1
      alors(ptif)=vide
      if(codgen)print*,ptgen-1,' --> ','[elseif]',' en ',ptgen
      return
  154 continue
c     [end_while]
c     gener goto debif
      call yggen2(goto,debif(ptif),gener,sizgen,ptgen,codgen,adress
     +          ,' ',start,inproc)
      gener(alors(ptif))=ptgen+1  ! goto apres while
      ptif=ptif-1
      return
  155 continue
c     [for_label]
      if(codgen)print*,'[for_label]',ival,ptfor
      valab(ptfor)=ival
      return
  156 continue
c     [exp_const]
      expcst=.true.
      if(codgen)print*,ptcst,' // ','[exp_const] '
      ptcst=0
      return
  157 continue
c     [ou]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [ou]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[ou] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).eq.vrais.or.const(ptcst+1).eq.vrais)then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(ou,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  158 continue
c     [et]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [et]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[et] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).eq.vrais.and.const(ptcst+1).eq.vrais)then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(et,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  159 continue
c     [gt]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [gt]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[gt] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).gt.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(gt,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  160 continue
c     [lt]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [lt]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[lt] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).lt.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(lt,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  161 continue
c     [eq]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [eq]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[eq] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).eq.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(eq,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  162 continue
c     [ge]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [ge]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[ge] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).ge.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(ge,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  163 continue
c     [le]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [le]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[le] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).le.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(le,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  164 continue
c     [ne]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [ne]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[ne] ',const(ptcst+1)
     +                  ,const(ptcst)
        if(const(ptcst).ne.const(ptcst+1))then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(ne,gener,sizgen,ptgen,codgen,bool,' ',start,inproc)
      endif
      typcst(ptcst)=entier
      return
  165 continue
c     [not]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[not] ',const(ptcst)
        if(const(ptcst).eq.faux)then
          const(ptcst)=vrais
        else
          const(ptcst)=faux
        endif
      else
        call yggen1(nnot,gener,sizgen,ptgen,codgen,bool,' '
     +              ,start,inproc)
      endif
      typcst(ptcst)=entier
      return
  166 continue
c     [add2]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [add2]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[add2] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)+const(ptcst+1)
      else
        call yggen1(add2,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  167 continue
c     [sub2]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [sub2]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[sub2] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)-const(ptcst+1)
      else
        call yggen1(sub2,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  168 continue
c     [conc2]
      ptcst=ptcst-1
      if(ptcst.lt.0)then
        print*,' UNDERFLOW DE PTCST  [conc2]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      if(codgen)print*,ptcst,' // ','[conc2] '
      indir=' '
      call yggen1(conc2,gener,sizgen,ptgen,codgen,chaine,indir
     +           ,start,inproc)
      return
  169 continue
c     [mul]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [mul]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[mul2] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)*const(ptcst+1)
      else
        call yggen1(mul,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  170 continue
c     [div]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [div]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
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
        call yggen1(div,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  171 continue
c     [add1]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[add1] ',const(ptcst)
      else
        call yggen1(add1,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  172 continue
c     [sub1]
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[sub1] ',const(ptcst)
        const(ptcst)=-const(ptcst)
      else
        call yggen1(sub1,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  173 continue
c     [exp]
      ptcst=ptcst-1
      if(ptcst.le.0)then
        print*,' UNDERFLOW DE PTCST  [exp]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      typcst(ptcst)=max(typcst(ptcst),typcst(ptcst+1))
      if(expcst)then
        if(codgen)print*,ptcst,' // ','[exponentielle] ',const(ptcst+1)
     +                  ,const(ptcst)
        const(ptcst)=const(ptcst)**const(ptcst+1)
      else
        call yggen1(expo,gener,sizgen,ptgen,codgen,typcst(ptcst),' '
     +             ,start,inproc)
      endif
      return
  174 continue
c     [valeur]
c     affect a rval une valeur
      if(typval.eq.990)then
c       pi
        typval=double
        rval=pid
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
      elseif(typval.eq.993)then
        typval=entier
        call inbcol(ival)
        rval=ival
      else
c      inconnu?
        print*,'ERROR valeur de ce mot_cle non implementee?..',typval
        nberr=nberr+1
      endif
      return
  175 continue
c     [fonction]
      if(expcst)then
        if(codgen)print*,ptcst,' // [fonction] '
        call ygpshc(const(ptcst),typcst(ptcst),gener,sizgen,ptgen
     +      ,rmem,mem,dmem,sizmem,adrval,codgen,faux,start,inproc)
        expcst=.false.
      endif
      call yggen3(foncin,cparam(ptoper),oper(ptoper)
     +     ,gener,sizgen,ptgen,codgen,entier,' ',start,inproc)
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
      if(ptoper.lt.0)then
        print*,' UNDERFLOW DE PTOPER  [fonction]'
        call enddev(0)
        stop 'Compiler internal error'
      endif
      return
  176 continue
c     [get_idfonction]
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,' GET_IDFONCTION:OVERFLOW DE PTOPER : CHANGER MXOPER='
     +        ,MXOPER
        stop 'Overflow  Get_idfonction'
      endif
      oper(ptoper)=typval
      cparam(ptoper)=0
      return
  177 continue
c     [err]
      print*,'######## ERROR: de syntaxe dans expression'               #FR
      print*,'########     Il manque peut etre une "," '                #FR
c     print*,'######## ERROR: of syntaxe in expression'                 #GB
c     print*,'########     Perhaps a "," is missing'                    #GB
      nberr=nberr+1
      goto 9998 
      return
  178 continue
c     [err_i]
      print*,'######## ERROR: de syntaxe dans instruction'              #FR
     + ,' graphique interactive'                                        #FR
c     print*,'######## ERROR: of syntaxe in instruction'                #GB
c    + ,' graphic interactif'                                           #GB
      nberr=nberr+1
      goto 9998 
      return
  179 continue
c     [err_g]
      print*,'######## ERROR: de syntaxe dans instruction'              #FR
     + ,' graphique '                                                   #FR
c     print*,'######## ERROR: of syntaxe in graphical instruction'      #GB
      nberr=nberr+1
      goto 9998 
      return
  180 continue
c     [err_idg]
      print*,'######## ERROR: de syntaxe dans identificateur'           #FR
     + ,' graphique '                                                   #FR
c     print*,'######## ERROR: of syntaxe in graphical identifier'       #GB
      nberr=nberr+1
      goto 9998  
      return
  181 continue
c     [err_make]
      print*,'######## ERROR: de syntaxe dans instruction make'         #FR
c     print*,'######## ERROR: of syntaxe in instruction make'           #GB
      nberr=nberr+1
      goto 9998 
      return
  182 continue
c     [err_id_topo]
      print*,'######## ERROR: de syntaxe dans instruction id_topo'      #FR
c     print*,'######## ERROR: of syntaxe in instruction id_topo'        #GB
      nberr=nberr+1
      goto 9998 
      return
  183 continue
c     [err_id_solut]
      print*,'######## ERROR: de syntaxe dans instruction id_solut'     #FR
c     print*,'######## ERROR: of syntaxe in instruction id_solut'       #GB
      nberr=nberr+1
      goto 9998 
      return
  184 continue
c     [err_writeg]
      print*,'######## ERROR: de syntaxe dans instruction writeg'       #FR
c     print*,'######## ERROR: of syntaxe in instruction writeg'         #Gb
      nberr=nberr+1
      goto 9998 
      return
  185 continue
c     [err_readg]
      print*,'######## ERROR: de syntaxe dans instruction readg'        #FR
c     print*,'######## ERROR: of syntaxe in instruction readg'          #Gb
      nberr=nberr+1
      goto 9998 
      return
  186 continue
c     [err_voir]
      print*,'######## ERROR: de syntaxe dans instruction voir'         #FR
c     print*,'######## ERROR: of syntaxe in instruction voir'           #GB
      nberr=nberr+1
      goto 9998  
      return
  187 continue
c     [err_destroy]
      print*,'######## ERROR: de syntaxe dans instruction destroy'      #FR
c     print*,'######## ERROR: of syntaxe in instruction destroy'        #GB
      nberr=nberr+1
      goto 9998  
      return
  188 continue
c     [err_supress]
      print*,'######## ERROR: de syntaxe dans instruction supress'      #FR
c     print*,'######## ERROR: of syntaxe  in  instruction supress'      #Gb
      nberr=nberr+1
      goto 9998  
      return
  189 continue
c     [err_get]
      print*,'######## ERROR: de syntaxe dans instruction get'          #FR
c     print*,'######## ERROR: of syntaxe  in  instruction get'          #GB
      nberr=nberr+1
      goto 9998  
      return
  190 continue
c     [err_set]
      print*,'######## ERROR: de syntaxe dans instruction set'          #FR
c     print*,'######## ERROR: of syntaxe  in  instruction set'          #GB
      nberr=nberr+1
      goto 9998  
      return
  191 continue
c     [err_sizeof]
      print*,'######## ERROR: de syntaxe dans instruction sizeof'       #FR
c     print*,'######## ERROR: of syntaxe  in  instruction sizeof'       #GB
      nberr=nberr+1
      goto 9998  
      return
  192 continue
c     [err_copy]
      print*,'######## ERROR: de syntaxe dans instruction copy'         #FR
c     print*,'######## ERROR: of syntaxe  in  instruction copy'         #GB
      nberr=nberr+1
      goto 9998  
      return
  193 continue
c     [err_visu3d]
      print*,'######## ERROR: de syntaxe dans instruction visu3d'       #FR
c     print*,'######## ERROR: of syntaxe  in  instruction visu3d'       #GB
      nberr=nberr+1
      goto 9998  
      return
  194 continue
c     [err_isovalue]
      print*,'######## ERROR: de syntaxe dans instruction isovalue'     #FR
c     print*,'######## ERROR: of syntaxe  in  instruction isovalue'     #GB
      nberr=nberr+1
      goto 9998  
      return
  195 continue
c     [err_deformed]
      print*,'######## ERROR: de syntaxe dans instruction deformed'     #FR
c     print*,'######## ERROR: of syntaxe  in  instruction deformed'     #GB
      nberr=nberr+1
      goto 9998  
      return
  196 continue
c     [err_vector]
      print*,'######## ERROR: de syntaxe dans instruction vector'       #FR
c     print*,'######## ERROR: of syntaxe  in  instruction vector'       #GB
      nberr=nberr+1
      goto 9998  
      return
  197 continue
c     [err_tensor]
      print*,'######## ERROR: de syntaxe dans instruction tensor'       #FR
c     print*,'######## ERROR: of syntaxe  in  instruction tensor'       #GB
      nberr=nberr+1
      goto 9998  
      return
  198 continue
c     [err_how2look]
      print*,'######## ERROR: de syntaxe dans instruction how2look'     #FR
c     print*,'######## ERROR: of syntaxe  in  instruction how2look'     #GB
      nberr=nberr+1
      goto 9998  
      return
  199 continue
c     [err_def_cut]
      print*,'######## ERROR: de syntaxe dans instruction def_cut'      #FR
c     print*,'######## ERROR: of syntaxe  in  instruction def_cut'      #GB
      nberr=nberr+1
      goto 9998  
      return
  200 continue
c     [err_decorations]
      print*,'######## ERROR: de syntaxe dans instruction decorations'  #FR
c     print*,'######## ERROR: of syntaxe  ini instruction decorations'  #GB
      nberr=nberr+1
      goto 9998  
      return
  201 continue
c     [err_functions]
      print*,'######## ERROR: de syntaxe dans instruction functions'    #FR
c     print*,'######## ERROR: of syntaxe  in  instruction functions'    #GB
      nberr=nberr+1
      goto 9998  
      return
  202 continue
c     [err_external]
      print*,'######## ERROR: de syntaxe dans instruction external'     #FR
c     print*,'######## ERROR: of syntaxe  in  instruction external'     #GB
      nberr=nberr+1
      goto 9998  
      return
  203 continue
c     [err_call]
      print*,'######## ERROR: de syntaxe dans instruction call'         #FR
c     print*,'######## ERROR: of syntaxe  in  instruction call'         #GB
      nberr=nberr+1
      goto 9998  
      return
  204 continue
c     [err_fortran]
      print*,'######## ERROR: de syntaxe dans instruction fortran'      #FR
     + ,' graphique'                                                    #FR
c     print*,'######## ERROR: of syntaxe  in  instruction fortran'      #GB
      nberr=nberr+1
      goto 9998  
      return
  205 continue
c     [err_dcl]
      print*,'######## ERROR: de syntaxe dans declaration'              #FR
c     print*,'######## ERROR: of syntaxe  in  declaration'              #GB
      nberr=nberr+1
      goto 9998  
      return
  206 continue
c     [err_function]
      print*,'######## ERROR: de syntaxe dans instruction function'     #FR
c     print*,'######## ERROR: of syntaxe  in  instruction function'     #GB
      nberr=nberr+1
      goto 9998  
      return
  207 continue
c     [err_parameter]
      print*,'######## ERROR: de syntaxe dans instruction parameter'    #FR
c     print*,'######## ERROR: of syntaxe  in  instruction parameter'    #GB
      nberr=nberr+1
      goto 9998  
      return
  208 continue
c     [err_open]
      print*,'######## ERROR: de syntaxe dans instruction open'         #FR
c     print*,'######## ERROR: of syntaxe  in  instruction open'         #GB
      nberr=nberr+1
      goto 9998  
      return
  209 continue
c     [err_inquire]
      return
  210 continue
c     [err_read]
      print*,'######## ERROR: de syntaxe dans instruction read'         #FR
c     print*,'######## ERROR: of syntaxe  in  instruction read'         #GB
      nberr=nberr+1
      goto 9998  
      return
  211 continue
c     [err_write]
      print*,'######## ERROR: de syntaxe dans instruction write'        #FR
c     print*,'######## ERROR: of syntaxe  in  instruction write'        #GB
      nberr=nberr+1
      goto 9998  
      return
  212 continue
c     [err_print]
      print*,'######## ERROR: de syntaxe dans instruction print'        #FR
c     print*,'######## ERROR: of syntaxe  in  instruction print'        #GB
      nberr=nberr+1
      goto 9998  
      return
  213 continue
c     [err_affectation]
      print*,'######## ERROR: de syntaxe dans instruction affectation'  #FR
c     print*,'######## ERROR: of syntaxe  in  instruction affectation'  #GB
      nberr=nberr+1
      goto 9998  
      return
  214 continue
c     [err_instruction]
      print*,'######## ERROR: de syntaxe dans instruction instruction'  #FR
c     print*,'######## ERROR: of syntaxe in instruction instruction'    #GB
      nberr=nberr+1
      goto 9998  
      return
  215 continue
c     [err_if]
      print*,'######## ERROR: de syntaxe dans instruction if'           #FR
c     print*,'######## ERROR: of syntaxe  in  instruction if'           #GB
      nberr=nberr+1
      goto 9998  
      return
  216 continue
c     [err_for]
      print*,'######## ERROR: de syntaxe dans instruction DO'           #FR
c     print*,'######## ERROR: of syntaxe  in  instruction DO'           #GB
      nberr=nberr+1
      goto 9998  
      return
  217 continue
c     [err_subroutine]
      print*,'######## ERROR: de syntaxe dans instruction subroutine'   #FR
c     print*,'######## ERROR: of syntaxe  in  instruction subroutine'   #GB
      nberr=nberr+1
      goto 9998  
      return
  218 continue
c     [errmotcle]
      print*,'######### ERROR:de mots cles'                             #FR
     &              ,' recuperation sur prochain token'                 #FR
c     print*,'######### ERROR:of key words'                             #GB
c    &              ,' recuperation on next token     '                 #GB
      nberr=nberr+1
      goto 9998
      return
  219 continue
c     [errparenthese]
      print*,'######## ERROR de parenthesage'                           #FR
     &              ,' recuperation sur prochain token'                 #FR
c     print*,'######## ERROR of parenthes   '                           #GB
c    &              ,' recuperation on next token     '                 #GB
      nberr=nberr+1
      goto 9998
      return
  220 continue
c     [errident]
      print*,'######## ERROR: manque identificateur'                    #FR
     &              ,' recuperation sur prochain token'                 #FR
c     print*,'######## ERROR: need a identifier    '                    #GB
c    &              ,' recuperation on next token     '                 #GB
      nberr=nberr+1
      goto 9998
      return
  221 continue
c     [errdata]
      print*,'######### ERROR: dans definition des data'                #FR
     &              ,' recuperation sur prochain token'                 #FR
c     print*,'######### ERROR: in data definition      '                #GB
c    &              ,' recuperation on next token     '                 #GB
      nberr=nberr+1
      goto 9998
      return
  222 continue
c     [errcommon]
      print*,'######### ERROR: dans definition des commons'             #FR
     &              ,' recuperation sur prochain token'                 #FR
c     print*,'######### ERROR: in commons definition      '             #GB
c    &              ,' recuperation on next token     '                 #GB
      nberr=nberr+1
      goto 9998
      return
  223 continue
c     [err_format]
      print*,'######## ERROR: L''instruction FORMAT n''est pas reconnue'#FR
c     print*,'######## ERROR:    instruction FORMAT is not recognized  '#GB
      nberr=nberr+1
      goto 9998
      return
  224 continue
c     [err_id_non_dcl]
      print*,'######## WARNING: identificateur non declare'             #FR
c     print*,'######## WARNING: identifier undefined      '             #GB
      goto 9998
      return
  225 continue
c     [err_param_non_dcl]
      print*,'######## ERROR: parameter non declare avant son'          #FR
c    +        ,' utilisation'                                           #FR
c     print*,'######## ERROR: parameter undefined   before it'          #GB
     +        ,' used       '                                           #GB
      nberr=nberr+1
      goto 9998
      return
  226 continue
c     [pop_mark]
      if(nlev.eq.0)then
        call instxt(outfil,
     +     'POP_MARK: Vous n''avez pas montre une fenetre!')            #FR
c    +     'POP_MARK: You have not pick a window!')                     #GB
        call afftxt(outfil)
        call dring
        return
      endif
      i=stkfen(lev)
      call mark_fen(.true.,i)
      if(tracet.ne.0)then
        write(tracet,*)' pop',fmark
        write(tracet,*)' mark',fmark
      endif
      return
      end
