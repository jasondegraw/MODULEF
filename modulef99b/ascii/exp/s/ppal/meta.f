c     nouvel introducteur de grammaire    (meta)
c          avec table d'analyses en data
c
c     une documentation est disponible dans meta.grammaire
c     dans le directory  gram de modulef
c
c     lit sur xxxxx la grammaire a compiler
c     ecrit sur std_output le listing ainsi que le debug
c       si on apelle yyyy la base du nom xxxx alors:
c       Ex  si xxxx='/udd/saltel/toto'
c          --> yyyy='toto'
c     ecrit sur yyyy.mots_cles le symbolique des mots cles de la grammaire
c          si l'option { | } alors
c              ecrit sur yyyy_datas.ins les tables d'analyse sous format data fortran
c              ecrit sur yyyy.datas les tables d'analyse formatees
c          sinon
c             ecrit sur yyyy.tab_analyse le binaire des tables d'analyse de la
c     ecrit sur yyyy_mots_cles.ins   les data des mots cles en format fortran
c     ecrit sur yyyy_ana.hxx         les table d'analyses
      program meta
c****************************************************************
c
c
      external scaner,analys,action,liregl
      integer analys,action
c
c
c
c
      integer sizpil,pile(111),ppile,debutg
      integer i
      data sizpil/111/

      call espion('META')
      debutg=1
1     continue
      ppile=1
      pile(1)=1
      i=analys(pile,debutg,action,sizpil,ppile,scaner,liregl)
      print*,'re-envoie de l"analyseur'
      goto 1
      end
c-----------------------------------------------------------------------
      integer function analys(pile,debutg,action,p,ppile,scan,liregl)
c
      save
c
      external liregl,action,scan
 
      integer p,ppile
      integer pile(p),debutg,action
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
c     liregl=subroutine faisant la lecture de la i eme regle
c
c
      integer type,vrai,ind
      integer elemen,act,tgoto,tscan
c
c
      data vrai/0/
c
c
c     init des actions  (action -1)
      analys=action(-1,0)
c
100   continue
      if (pile(ppile).lt.0) then
        goto 1
      elseif(pile(ppile).eq.0) then
        goto 2
      else
        goto 3
      endif
c
1     continue
c     return faux
      ppile=ppile-1
      if(ppile.le.0)goto 9999
      pile(ppile)=pile(ppile)+1
      goto 100
c
2     continue
c     return true
      ppile=ppile-1
      if(ppile.le.0)goto 9999
c
20    continue
      ind=pile(ppile)
      call liregl(ind,elemen,act,tgoto,tscan)
21    continue
      if(act.eq.0)then
         analys=vrai
      elseif(act.lt.0)then
         analys=action(abs(act),type)
      else
         analys=action(act,type)
         analys=vrai
      endif
c     si action renvoie faux ( predicat utilisateur)
      if(analys.ne.vrai)then
        pile(ppile)=pile(ppile)+1
        goto 100
      endif
c     adresse instruction suivante ou return(t/f) en sommet de pile
      if(tscan.eq.vrai)then
        call scan(type)
      endif
      pile(ppile)=tgoto
      goto 100
c
3     continue
c     terminal ou non terminal; lire regle du sommet de pile
      ind=pile(ppile)
      call liregl(ind,elemen,act,tgoto,tscan)
      if (elemen.lt.0) then
        goto 31
      elseif(elemen.eq.0) then
        goto 21
      else
        goto 33
      endif
31    continue
c     non terminal ; on empile le numero du non-terminal ( en >0)
      ppile=ppile+1
      if(ppile.gt.p)goto 9998
      pile(ppile)=-elemen
      goto 100
c
33    continue
c     terminal
      if(elemen.eq.type)goto 20
      pile(ppile)=pile(ppile)+1
      goto 100
c
c
c
9999  continue
      print*,'analys:underflow de la pile'
      ppile=1
      pile(ppile)=debutg
      return
c
c
9998  continue
      print*,'analys:overflow de la pile'
      return
      end
c-----------------------------------------------------------------------
      subroutine liregl(ind,ielm,iact,igoto,iscan)
      integer ielm,iact,igoto,iscan
      integer ind
c
c
c     tables d'analyses
cxxxxx      include 'meta_datas.ins'
c     ===========datas du binaire genere============
        integer maxrgl
             parameter (maxrgl= 253)
      integer elemen(maxrgl),act(maxrgl),tgoto(maxrgl),tscan(maxrgl)
      data (elemen(i),i=   1, 228)  /   0,  -6,   0, -15,   0, 123,   0
     +, 500,  35,  36, 124, 125,-229,   0, -22,   0,-213,   0,  46,-213
     +,   0, -42, -48,  35,   0,-164,   0, -60,   0,-164,   0, -60,   0
     +, -36,   0, 500,   0,-210,   0,-219,   0, 400,   0,-210,   0,-219
     +,   0,  91,   0, 400,-225,   0,  93,-234,   0,-210,   0,-219,   0
     +,-210,   0, 300, -66,-235,   0, -73,   0, 124,   0, -73,-229,   0
     +, -78,   0, -78,   0,   0,  42,  45,   0, -78,   0, -85,   0,-172
     +,  36,   0, 500,   0,   0, 400,   0,   0,-225,   0, 400,   0,   0
     +,   0, 500,   0,   0,   0,-197,   0,  34,  58,   0, 400,   0,   0
     +,-225,   0,  47,   0, 400,   0,   0,  60,   0, 400,   0,   0,  62
     +,-240,   0,-225,   0,  47,-222,   0,  92,   0, 400,   0,   0,   0
     +,  60,   0, 400,   0,   0,   0,  62,-240,   0,-225,   0,  92,-224
     +,   0,  40,   0, -66,   0,  41,-249,   0,  35,   0,   0,-182,   0
     +,  60,   0, 400,-225,   0,  62,-240,   0,  60,   0, 400,   0,   0
     +,-225,   0,  62,-240,   0,  91,   0, 400,   0,   0,-225,   0,  59
     +,   0, 400,-225,   0,  93,-234,   0,  91,   0, 400,-225,   0,  59
     +,   0, 400,-225,   0,  93,-234,   0,  61,-241,   0,  59,-223,   0
     +,  59,  46,   0, 300,-245,   0,   0,   0,   0,   0,  59,  46,   0
     +   /
      data (   act(i),i=   1, 228)  /   0,   0,   0,   0,   0,   0,   0
     +,  26,  26,  26,  26,   0,   0,   0,   0,   0,   0,   0,  33,   0
     +,   0,   0,   0,   0,   0,  22,   0,   0,   0,   0,   0,   0,   0
     +,   0,   0,   6,   0,   0,   0,   7,   0,   8,   0,   0,   0,   9
     +,   0,   0,   0,  10,   0,   0,   0,   0,   0,   0,   0,   9,   0
     +,   0,   0,  29,  20,   0,   0,   0,   0,  12,   0,  20,   0,   0
     +,   0,   0,  13,   0,  20,  14,  15,   0,  20,   0,   0,   0,   0
     +,   0,   0,  18,   0,   4,  18,   0,   3,   0,   0,  18,   0,   3
     +,  30,  18,   0,   4,  30,   0,   0,  18,   0,   0,  18,   0,  23
     +,   0,   0,   0,   0,  18,   0,  24,   0,   0,  18,   0,  31,   0
     +,   0,   0,   0,   0,   0,   0,   0,   0,   0,  18,   0,  24,  30
     +,   0,   0,  18,   0,  31,  30,   0,   0,   0,   0,   0,   0,   0
     +,   0,   0,   0,   0,   0,   0,   0,   0,  18,   0,  30,   0,   0
     +,   0,   0,  11,   0,   0,   0,   0,   0,   0,   0,  18,   0,   5
     +,   0,   0,   0,   0,   0,   0,   0,  18,   0,   1,   0,   0,   0
     +,   0,   1,   0,   0,   2,   0,   0,   0,   0,   1,   0,   0,   0
     +,   0,   1,   0,   0,   2,   0,   0,  16,   0,   0,   0,   0,   0
     +,   0,  33,   0,   0,   0,   0,9001,9002,9003,9004,   0,  33,   0
     +   /
      data ( tgoto(i),i=   1, 228)  /   2,   4,  -1,   0,  -1,   8,   0
     +,   8,   8,   8,   8,   0,   0,  -1,  17,  19,  15,  -1,  15,  15
     +,   0,   0,   0,  26,  30,  28,  -1,   0,  -1,  32,  34,   0,  -1
     +,   0,  -1,  38,  -1,  40,  -1,   0,  -1,  44,  -1,  46,  -1,   0
     +,  -1,  50,  -1,  53,  53,  -1,  56,  56,  -1,  58,  -1,   0,  -1
     +,  62,  -1,   0,   0,   0,  -1,  68,  -1,  70,   0,  68,  68,  -1
     +,  75,  -1,  77,   0,  75,  81,  81,  83,   0,  -1,   0,  -1,   0
     +,  88,  96,  90,  91, 104,  93,  94, 104, 104,  -1,  98, 100,  99
     +, 104, 102, 106, 103, 104,   0,   0,   0, 109, 114, 111, 112,   0
     +,   0,  -1, 116, 132, 118, 119, 129, 121, 127, 123,  -1, 124, 129
     +, 129,  -1, 129,  -1,   0,   0,  -1, 134, 152, 136, 138, 137, 149
     +, 140, 147, 142,  -1, 143, 144, 149, 149,  -1, 149,  -1,   0,   0
     +,  -1, 154, 159, 156,  -1,   0,   0,  -1, 161, 162,   0,   0,  -1
     +, 166,  -1, 169, 169,  -1,   0,   0,  -1, 174,  -1, 176, 177, 179
     +, 179,  -1,   0,   0,  -1, 184,  -1, 186, 187, 189, 189,  -1, 191
     +, 194, 189, 189,  -1,   0,   0,  -1, 199,  -1, 202, 202,  -1, 204
     +, 207, 202, 202,  -1,   0,   0,  -1,   0,   0,  -1,   0, 216,  -1
     +,   0,   0, 216,   0,   0,  -1,   0,   0,   0, 226,   0,   0, 226
     +   /
      data ( tscan(i),i=   1, 228)  /   0,   1,   1,   1,   1,   0,   1
     +,   0,   0,   0,   0,   0,   1,   1,   1,   1,   1,   1,   0,   1
     +,   1,   1,   1,   0,   1,   1,   1,   1,   1,   1,   1,   1,   1
     +,   1,   1,   0,   1,   1,   1,   1,   1,   0,   1,   1,   1,   1
     +,   1,   0,   1,   0,   1,   1,   0,   1,   1,   1,   1,   1,   1
     +,   1,   1,   0,   1,   1,   1,   1,   1,   0,   1,   1,   1,   1
     +,   1,   1,   1,   1,   1,   0,   0,   1,   1,   1,   1,   1,   1
     +,   0,   1,   1,   1,   0,   1,   1,   0,   1,   1,   1,   1,   1
     +,   0,   1,   1,   1,   0,   1,   1,   0,   0,   1,   1,   1,   0
     +,   1,   1,   0,   1,   1,   1,   0,   0,   1,   1,   1,   0,   0
     +,   1,   1,   1,   1,   0,   1,   1,   0,   1,   1,   1,   1,   0
     +,   0,   1,   1,   1,   1,   0,   0,   1,   1,   1,   1,   0,   1
     +,   1,   0,   1,   1,   1,   0,   1,   1,   1,   1,   0,   1,   1
     +,   0,   1,   0,   1,   1,   0,   1,   1,   0,   1,   1,   1,   0
     +,   1,   1,   0,   1,   1,   0,   1,   1,   1,   0,   1,   1,   0
     +,   1,   0,   1,   1,   0,   1,   1,   0,   1,   0,   1,   1,   0
     +,   1,   0,   1,   1,   0,   1,   1,   0,   1,   1,   0,   1,   1
     +,   0,   0,   0,   0,   1,   1,   1,   1,   1,   1,   1,   0,   0
     +   /
      data (elemen(i),i= 229, 253)  /   0,  59,  46,   0,   0,   0,   0
     +,  41,  59,  46,   0,   0,   0,  59,  46,   0,   0,  59,  46,   0
     +,   0,  40,  59,  46,   0
     +   /
      data (   act(i),i= 229, 253)  /9005,9013,  33,   0,9013,9006,9007
     +,   0,9013,  33,   0,9008,9009,   0,  33,   0,9010,   0,  33,   0
     +,9012,   0,   0,  33,   0
     +   /
      data ( tgoto(i),i= 229, 253)  / 230,   0, 233, 230,   0,   0, 236
     +,   0,   0,   0, 236,   0, 242,   0,   0, 242, 246,   0,   0, 246
     +, 250,   0,   0,   0, 250
     +   /
      data ( tscan(i),i= 229, 253)  /   1,   1,   0,   0,   1,   1,   1
     +,   1,   1,   0,   0,   1,   1,   1,   0,   0,   1,   1,   0,   0
     +,   1,   1,   1,   0,   0
     +   /
c
      ielm=elemen(ind)
      iact=act(ind)
      igoto=tgoto(ind)
      iscan=tscan(ind)
c
      return
      end
c-----------------------------------------------------------------------
      subroutine scaner(type)
c
      save
c
      integer type
c
c
c     lit sur si le texte a analyser
c     ecrit sur lo ses commentaires
c
c     renvoit dans type le numero du terminal trouve
c     type=valeur du caractere si special
c     type=300 si nombre>0, (valeur dans ival)
c     type=400 si ident(alpha_numerique), (ident=chaine carac)
c                                           (sizden=nb carac)
c     type=500 si caracteres entre quotes  (ident=chaine carac)
c                                           (sizden=nb carac)
c
c     ident character(256)*1
c     type=valeur du mot cle
c
c
c
c        commons des renvois du scanner
      common/ident/ptbuf,ival,sizden
      integer ptbuf,ival,sizden
      common/identc/ident
      character ident*256

c     common de l'etiquette courante de lecture
      common/letiq/etiq
      integer etiq
c
      external nombre
      logical nombre,comment
c
      integer ncarlu
      parameter (ncarlu=256)
      integer icount,ifcmm,i,nbclue,ptb1
      character buf*256
      character tr1*30
      integer itr1(30)
      integer j
c
c
      data icount/0/
      data tr1/'.+-[*,=;''"]|/:()<>^`#$%&{}!?@\\'/
      data itr1/ 46, 43, 45, 91, 42, 44, 61, 59, 39, 34, 93, 124, 47,
     +           58, 40, 41, 60, 62, 94, 96, 35, 36, 37, 38, 123, 125,
     +           33, 63, 64, 92/
c
      if(icount.eq.0)then
        comment = .false.
        ptbuf= 256
        nbclue=0
        goto 3
      endif
c
c
2     continue
c     on bouffe les blancs et les commentaires
c     ----------------------------------------
      ptbuf=ptbuf+1
      if(ptbuf.gt.nbclue)goto 3
      if(comment) then
        ifcmm=index(buf(ptbuf:nbclue),'*/')
        if(ifcmm.eq.0) then
          goto 3
        else
          ptbuf = ptbuf + ifcmm + 1
          comment = .false.
          goto 2
        endif
      endif
      if(buf(ptbuf:ptbuf).eq.' ') goto 2
c
c       teste debut de  commentaire /*
c
      if(buf(ptbuf:ptbuf).eq.'/'.and.buf(ptbuf+1:ptbuf+1).eq.'*')then
        ptbuf=ptbuf+2
        comment = .true.
        goto 2
      endif
      if(buf(ptbuf:ptbuf).eq.'''')then
c       test si 'chaine'
c       -----------------
        sizden=0
1       continue
        ptbuf=ptbuf+1
        if(ptbuf.gt.nbclue)then
          print*,'++++++warning: il manque '' avant la fin de la ligne'
        else
          if(buf(ptbuf:ptbuf).ne.'''')then
c           on bouffe tout sauf '
            sizden=sizden+1
            ident(sizden:sizden)=buf(ptbuf:ptbuf)
            goto 1
          else
c           on teste si on a ''
            if(buf(ptbuf+1:ptbuf+1).eq.'''')then
              sizden=sizden+1
              ident(sizden:sizden)=buf(ptbuf:ptbuf)
              ptbuf=ptbuf+1
              goto 1
            endif
          endif
        endif
c       la chaine est dans ident et a sizden caracteres
        type=500
        ident(sizden+1:)=' '
      elseif(nombre(buf)) then
c       nombre
c       ------
        type=300
      elseif((lge(buf(ptbuf:ptbuf),'a').and.lle(buf(ptbuf:ptbuf),'z'))
     +  .or. (lge(buf(ptbuf:ptbuf),'A').and.lle(buf(ptbuf:ptbuf),'Z'))
     +  .or.      buf(ptbuf:ptbuf).eq.'_')                          then
c       identificateur
c       --------------
        ptb1 = ptbuf
        sizden=0
300     continue
        sizden=sizden+1
        ptbuf=ptbuf+1
        if(ptbuf.le.nbclue) then
        if((lge(buf(ptbuf:ptbuf),'a').and.lle(buf(ptbuf:ptbuf),'z')).or.
     +     (lge(buf(ptbuf:ptbuf),'A').and.lle(buf(ptbuf:ptbuf),'Z')).or.
     +          buf(ptbuf:ptbuf).eq.'_'.or.
     +     (lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9')))
     +     goto 300
           ptbuf=ptbuf-1
         endif
c       fin de l'ident il est dans ident et a sizden caracs
c       c'est un identificateur
        ident=buf(ptb1:)
        ident(sizden+1:)=' '
        type=400
      else
c
c       teste si c'est un caractere special
c       -----------------------------------
        do 10 i=1,30
          if(buf(ptbuf:ptbuf).eq.tr1(i:i)) then
            type = itr1(i)
            return
          endif
10      continue
        write(*,9999)icount,(' ',i=1,ptbuf-1),'|'
        print*,'++++++++++ caractere inconnu on le saute +++++++++++'
        goto 2
      endif
      return
 
88    continue
      etiq=etiq-1
      if(etiq.lt.10)then
        print*,'+++++++++ warning, il manque le point de fin ++++++++'
        type=46
        return
      else
        close(etiq+1)
      endif
c
c     lecture de la carte
c     -------------------
3     continue
      ptbuf=0
      read (etiq,'(a256)',err=3,end=88)buf
      icount=icount+1
      do 13 i=ncarlu,1,-1
      if (buf(i:i).ne.' ') then
        nbclue=i
        write(*,9998) icount,buf(1:nbclue)
        if(buf(1:9).eq.'%include '.or.buf(1:9).eq.'%INCLUDE ')then
          do 331 j=10,nbclue
            if(buf(j:j).ne.' ')then
              etiq=etiq+1
              open(etiq,file=buf(j:nbclue),status='old')
              goto 3
            endif
331       continue
          stop 'erreur dans include '
        endif
        goto 2
      endif
13    continue
      write(*,9998) icount,' '
      goto 3
9998  format(1x,i4,3x,2h: ,a)
9999  format(1x,i4,3x,2h: ,256a1)
      end
c-----------------------------------------------------------------------
      logical function nombre(buf)
      character buf*256
c
      common/ident/ptbuf,ival,sizden
      integer ptbuf,ival,sizden
c
      if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9')) then
c       c'est un nombre
        ival=0
10      continue
        ival=ival*10+ichar(buf(ptbuf:ptbuf))-ichar('0')
        ptbuf=ptbuf+1
        if(ptbuf.le.256) then
          if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))
     +       goto 10
        endif
        ptbuf=ptbuf-1
        nombre=.true.
      else
c       ce n'est pas un nombre
        nombre=.false.
      endif
      return
      end
c-----------------------------------------------------------------------
      integer function action(iact,type)
c     +++++++++++++++++++++++++++++
      integer iact,type
c
c      commons du scanner
c
      common/ident/ptbuf,ival,sizden
      integer ptbuf,ival,sizden
      common/identc/ident
      character ident*256
c
c      commons de la declaration des identificateurs
c
c     mxid=nombre maxi d'id (actions,terminaux,mots_cles,non_terminaux)
      parameter(mxid=1000,mxcara=20000)
      common/identi/nbid,nbcar,valid(mxid),nbcid(mxid),typid(mxid)
     +             ,adrid(mxid),affid(mxid),refid(mxid),linkid(mxid)
      integer nbid,nbcar,valid,nbcid,typid,adrid,refid,linkid
      logical affid
c
      integer mxhcod,nul
      parameter(mxhcod=255,nul=-1)
      integer htable
      common/hhcode/htable(0:mxhcod)
c     htable table de h_code, pointe sur linkid,adrid,...
c
      common/idntic/string
      character string(mxcara)*1

c     common de l'etiquette courante de lecture
      common/letiq/etiq
      integer etiq
c
c      valid=valeur de l'identificateur
c      nbcid=nombre de caracteres de l'identificateur
c      typid=type de l'identificateur
c              1=non terminal valid=adresse dans les tables de generatio
c              2=terminal     valid=valeur  du terminal
c              3=action       valid=numero d'action
c              4=motcle       valid=valeur du mot cle
c              5=label        valid=adresse dans les tables de generatio
 
c      affid=true si une valeur a ete affectee a l'element
c      refid=nombre de reference sur l'element
c      adrid=adresse dans string du debut de l'identificateur
c      linkid=tableau des collisions pour h_code
c      string=ensemble des identificateurs en caracteres
c      nbid=nombre d'identificateurs presents
c      nbcar=nombre de caracteres occupes dans string
c
      parameter(mxval=100,mxoper=50)
c
c     mxval=taille de la pile d'evaluation des expressions
c     mxoper = taille de la pile des operateurs
c
c      piles d'evaluation
      integer ptstk,debut(mxval),vrais(mxval),erreur(mxval),faux(mxval)
     +             ,eval(mxval)
c            debut ref sur tables de generation debut de la regle
c            vrais ref sur tables de generation champs vrais de la regle
c            erreur  ref sur tables de generation champs erreur  de la r
c            faux  ref sur tables de generation champs faux du debut
c                                     de la regle
c            donner la valeur de la regles ( oui , non , undef)
       integer oui,non,undef
       parameter (oui=1,non=2,undef=3)
       integer xet(1:3,1:3),xou(1:3,1:3),xnot(1:3)
c
c      flag indiquant si on est en train de traiter des actions
      logical factio
c      flag indiquant si on a deja defini la tete de la grammaire
      logical ftete
c      adresse de debut de l'action precedante
      integer debact
c
c     flags de debugging
      logical dbug,dbug1,datas,inscan
c     pour le listing des data:
c     language de sortie  'f'(ortran)  ou 'c'(++)  ou rien ' '
      character*1 lang
c     pile des operateurs
      integer oper(mxoper),ptoper
c
c
      parameter(mxregl=9999)
c      4 tables de generations
      integer elemen(mxregl),act(mxregl),tgoto(mxregl)
     +       ,tscan(mxregl)
c      nombre de regles generees
      integer nbrgls
c
c      valeur maxi des mots cles ou terminaux
       integer mxafct
c
c       
       integer i,j,k,l,deb,fin
c
c      noms fichiers de generation
      character*90 filana,filcle,filgra,fildat,filscn,fildata
c
      integer vide
      parameter(vide=0)
c
      integer noterm,term,actioo,motcle,label,predic
      parameter(noterm=1,term=2,actioo=3,motcle=4,label=5)
      parameter(predic=-noterm)
c
      integer ou,et,aster,not,egal
      parameter(ou=1,et=2,aster=3,not=4,egal=5)
c
      integer scan,noscan,retrnt,retrnf
      parameter(scan=0,noscan=1,retrnt=0,retrnf=-1)
c
      integer new,old
      parameter(new=1,old=0)
c
c
cccccc  pour recuperer les identificateurs en caracteres  cccc
      character ciden1*80
c
      save
c
       data xet/ oui  ,non  ,undef,
     +           non  ,non  ,non  ,
     +           undef,non  ,undef  /
       data xou/ oui  ,oui  ,oui  ,
     +           oui  ,non  ,undef,
     +           oui  ,undef,undef /
       data xnot/ non ,oui  ,undef /
c
      action=0
      if(iact.gt.9000)goto 9000
      if(iact.eq.0)return
      if(iact.eq.-1)then
      print*,'initialisation des actions'
9999  print*,'prefix du nom des fichiers associes'
      print*,' .grammaire _mot_cles .tab_analyse _datas.ins'
      filana=' '
      filcle=' '
      filgra=' '
      fildat=' '
      fildata=' '
      filscn=' '
      read(*,'(a70)',err=9999)filana

      do 103 fin=len(filana),1,-1
        if(filana(fin:fin).ne.' ')then
          do 102 deb=1,fin
            if(filana(deb:deb).ne.' ')then
              l=fin-deb+1
              ifilana=l
              if(deb.ne.1)then
                do 101 i=1,l
                  k=deb+i-1
                  filana(i:i)=filana(k:k)
101               continue
              endif
              if(l.lt.len(filana))filana(l+1:)=' '
              ifilana=ifilana+1
              goto 9990
            endif
102         continue
        endif
103   continue
      goto 9999
      
9990  continue
c     pour la grammaire on garde le nom complet
      filgra(1:ifilana)=filana
      filgra(ifilana:)='.grammaire'
c     pour les autres on prend la base du nom
      do 104 i=ifilana,1,-1
        if(filana(i:i).eq.'/')then
          k=0
          do 106 j=i+1,ifilana
            k=k+1
            filana(k:k)=filana(j:j)
106       continue
          ifilana=k
          filana(ifilana:)=' '
          goto 105
        endif
104   continue     
105   continue
      filcle(1:ifilana)=filana
      filcle(ifilana:)='.mots_cles'
      filscn(1:ifilana)=filana
      filscn(ifilana:)='_mots_cles.ins'
      fildat(1:ifilana)=filana
      fildat(ifilana:)='_datas.ins'
      fildata(1:ifilana)=filana
      fildata(ifilana:)='.data'
      filana(ifilana:)='.tab_analyse'
 
      print*,'On lit la grammaire sur: filgra=',filgra
      print*,'On generera eventuellement:'
      print*,'Les mots cle sur: filcle=',filcle
      print*,'Les mots cle en data du langage sur: filscn=',filscn
      print*,'Les tables d''analyse en data fortran sur: fildat=',fildat
      print*,'Les tables d''analyse formattees sur: fildata=',fildata
      print*,'Les tables d''analyse en binaire sur: filana=',filana
c      ouverture du fichier de lecture de la grammaire
      etiq=10
      open(etiq,file=filgra,form='formatted',status='old')
      rewind etiq
c
      ptstk=0
      ptoper=0
      ptbuf=256
c      on n'utilise pas la premiere adresse afin de pouvoir
c      stoker en zone tgoto -iadr sans ambiguitee avec retrnf (-1)
c       on donne un type impossible
      nbid=1
      typid(1)=0
c     init des collisions
      do 9996 i=1,mxid
        linkid(i)=nul
9996  continue
c     init table h_code
      do 9995 i=0,mxhcod
        htable(i)=nul
9995  continue
c
      nbcar=0
      nbrgls=1
      nberr=0
      nbwarn=0
      factio=.false.
      ftete=.false.
c      tete de la grammaire en 1
      elemen(1)=vide
      act(1)=vide
      tscan(1)=scan
      dbug=.false.
      dbug1=.false.
c     pas de listing des data
      lang='f'
      inscan =.false.
      datas=.false.
      mxafct=256
      return
      endif
c     actions calcul des expressions
cqw      if(ptstk.gt.0) then
cqw        print 8971,iact,nbrgls,ptstk
cqw     &            ,debut(ptstk),vrais(ptstk),faux(ptstk),erreur(ptstk
cqw      else
cqw        print 8971,iact,nbrgls,ptstk
cqw      endif
cqw8971  format('         action=',i4,',nbrgls=',i4,',ptstk=',i4
cqw     &      ,',debut=',i4,',vrais=',i4,',faux=',i4,',erreur=',i4)
c-----------------------------------------------------------------------
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21
     +    ,22,23,24,25,26,27,28,29,30,31,32,33
     +    ),iact
c-----------------------------------------------------------------------
c
 1    continue
c      print*,'action'    toujours precede par empty pour la premiere ac
      call dclid(ident,sizden,actioo,iadr,ires)
      refid(iadr)=refid(iadr)+1
      if(.not.factio)then
        factio=.true.
        act(debut(ptstk))=-iadr
        debact=debut(ptstk)
      else
c        on genere une bulle car la derniere act pointe sur le champ
c        de regle en pile
        nbrgls=nbrgls+1
        elemen(nbrgls)=vide
        act(nbrgls)=-iadr
        tscan(nbrgls)=noscan
        tgoto(nbrgls)=vrais(ptstk)
        tgoto(debact)=nbrgls
c         transfert du scan de la derniere action
        tscan(nbrgls)=tscan(debact)
        tscan(debact)=noscan
        debact=nbrgls
       endif
      goto 10000
c
 2    continue
c     print*,'finaction'
      factio=.false.
      goto 10000
c
 3    continue
c     print*,'terminal'
      call dclid(ident,sizden,term,iadr,ires)
      refid(iadr)=refid(iadr)+1
      elemen(debut(ptstk))=-iadr
      eval(ptstk) = undef
      goto 10000
c
 4    continue
c     print*,'terminalc'
      if(sizden.gt.1)then
        call dclid(ident,sizden,motcle,iadr,ires)
        refid(iadr)=refid(iadr)+1
        elemen(debut(ptstk))=-iadr
      elseif(sizden.eq.1) then
c       un seul caractere
        call dclid(ident,1,motcle,iadr,ires)
        refid(iadr)=refid(iadr)+1
        valid(iadr)=ichar(ident(1:1))
        affid(iadr)=.true.
        elemen(debut(ptstk))=-iadr
      else
        print *,' pb scan ....................'
      endif
      eval(ptstk) = undef
      goto 10000
c
 5    continue
c     print*,'nonterminal'
      call dclid(ident,sizden,noterm,iadr,ires)
      refid(iadr)=refid(iadr)+1
      elemen(debut(ptstk))=-iadr
      eval(ptstk) = undef
      goto 10000
c
 6    continue
c     print*,'dclmotcle'
      call dclid(ident,sizden,motcle,iadr,ires)
      if(affid(iadr))then
        call mark
        print*,'+++++++ warning mot_cle deja affecte'
     +        ,' a la valeur:',valid(iadr)
     +        ,' on prend la derniere valeur ++++'
        nbwarn=nbwarn+1
        affid(iadr)=.false.
      endif
      iadcle=iadr
      goto 10000
c
 7    continue
c     print*,'affectmotcle'
      iadr=iadcle
      if(.not.affid(iadr))then
        valid(iadr)=ival
        mxafct=max(mxafct,ival)
      endif
      affid(iadr)=.true.
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
 8    continue
c      print*,'dclterm'
      call dclid(ident,sizden,term,iadr,ires)
      iadtrm=iadr
c      if(affid(iadr))then
c        print*,'++++++++++++++ erreur terminal deja affecte +++++++++++'
c        goto 9998
c      endif
      goto 10000
c
 9     continue
c      print*,'affectterm'
      iadr=iadtrm
      if(.not.affid(iadr))then
        valid(iadr)=ival
        mxafct=max(mxafct,ival)
      else
        if(valid(iadr).ne.ival)then                           
          print*,'++ erreur terminal deja affecte a une autre valeur ++'
          print*,'       ancienne=',valid(iadr),'   nouvelle=',ival
          goto 9998
        endif
      endif
      affid(iadr)=.true.
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
10    continue
c      print*,'dclaction'
      call dclid(ident,sizden,actioo,iadr,ires)
      iadtrm=iadr
      if(affid(iadr))then
        call mark
        print*,'++++++++++++++ erreur action  deja affectee +++++++++++'
        goto 9998
      endif
      goto 10000
c
11    continue
c      print*,'dclnterm'
      call dclid(ident,sizden,noterm,iadr,ires)
      iadtrm=iadr
      if(affid(iadr))then
c       il y a deja eu une declaration vraie
        call mark
        print*,'+++++++++++++ erreur non_terminal deja affecte +++++++'
        goto 9998
      endif
c     dans valid on met l'adresse de
c     ce non_terminal dans la pile de generation
c      empile
      ptstk=ptstk+1
      if(ptstk.gt.mxval)then
        print*,'++++ erreur overflow de ptstk++++++'
        ptstk=mxval
      endif
      nbrgls=nbrgls+1
      affid(iadr)=.true.
      valid(iadr)=nbrgls
      debut(ptstk)=nbrgls
      elemen(nbrgls)=vide
      act(nbrgls)=vide
      tscan(nbrgls)=noscan
      goto 10000
c
12    continue
c      print*,'operateurou'
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,'++++ erreur overflow de ptoper++++++'
        ptoper=mxoper
      endif
      oper(ptoper)=ou
      goto 10000
c
13    continue
c      print*,'operateuret'
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,'++++ erreur overflow de ptoper++++++'
        ptoper=mxoper
      endif
      oper(ptoper)=et
      goto 10000
c
14    continue
c      print*,'operateuraster'
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,'++++ erreur overflow de ptoper++++++'
        ptoper=mxoper
      endif
      oper(ptoper)=aster
      goto 10000
c
15    continue
c      print*,'operateurnot'
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,'++++ erreur overflow de ptoper++++++'
        ptoper=mxoper
      endif
      oper(ptoper)=not
      goto 10000
c
16    continue
c      print*,'operateuregal'
      ptoper=ptoper+1
      if(ptoper.gt.mxoper)then
        print*,'++++ erreur overflow de ptoper++++++'
        ptoper=mxoper
      endif
      oper(ptoper)=egal
      goto 10000
c
17    continue
      goto 10000
c--------------------------------------------------
18    continue
c      print*,'empty'
      ptstk=ptstk+1
      if(ptstk.gt.mxval)then
        print*,'++++ erreur overflow de ptstk++++++'
        ptstk=mxval
      endif
      if(nbrgls+4.gt.mxregl)then
        print*,'++++ erreur overflow des regles++++++'
        print *,' augmenter mxregl =',mxregl
        stop 'meta'
      endif
cc
      nbrgls=nbrgls+1
 
      debut(ptstk)=nbrgls
      vrais(ptstk)=nbrgls+2
      erreur(ptstk)=nbrgls+3
      faux(ptstk)=nbrgls+1
      eval(ptstk) = oui
c
      elemen(nbrgls)=0
      tscan(nbrgls)=noscan
      act(nbrgls)=vide
      tgoto(nbrgls)=nbrgls+2
c
      nbrgls=nbrgls+1
      elemen(nbrgls)=vide
      act(nbrgls)=vide
      tscan(nbrgls)=noscan
      tgoto(nbrgls)=retrnf
c
      nbrgls=nbrgls+1
      elemen(nbrgls)=vide
      act(nbrgls)=vide
      tscan(nbrgls)=noscan
      tgoto(nbrgls)=retrnt
c
      nbrgls=nbrgls+1
      elemen(nbrgls)=vide
      act(nbrgls)=vide
      tscan(nbrgls)=noscan
      tgoto(nbrgls)=retrnf
      goto 10000
c
19    continue
      goto 10000
c
20    continue
c      print*,'qnuoperateur ',oper(ptoper),'   ptoper=',ptoper
c
      goto(2001,2002,2003,2004,2005),oper(ptoper)
      print*,'+++++++++++++++++++++ operateur inconnu ++++++++++++'
      goto 9998
c
2001  continue
c     ou
      if(eval(ptstk-1).eq.oui) then
        call mark
        print*,'++++++++++ warning cas "vrais" | b : on perd  b +++++'
        nbwarn=nbwarn+1
c       on ne garde que la regle en ptstk-1, on perd celle en ptstk
      else
        if(eval(ptstk-1).eq.non) then
          call mark
          print*,'++++++++++ warning cas "faux" | b  c''est bizarre +++'
          nbwarn=nbwarn+1
        endif
        if(eval(ptstk).eq.non) then
          call mark
          print*,'++++++++++ warning cas b | "faux"  c''est bizarre +++'
          nbwarn=nbwarn+1
        endif
        tgoto(faux(ptstk-1))=debut(ptstk)
        tgoto(erreur(ptstk-1))=erreur(ptstk)
        tgoto(vrais(ptstk-1))=vrais(ptstk)
        vrais(ptstk-1)=vrais(ptstk)
        erreur(ptstk-1)=erreur(ptstk)
        faux(ptstk-1)=faux(ptstk)
        eval(ptstk-1)=xou(eval(ptstk),eval(ptstk-1))
      endif
      ptstk = ptstk - 1
      if(ptstk.lt.0)then
        print*,'++++ erreur underflow de ptstk++++++'
        ptstk=0
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
2002  continue
c      concatenation (et)
      if(eval(ptstk-1).eq.non) then
        call mark
        print*,'++++++++++ warning cas "faux" b : on perd  b ++++++++'
        nbwarn=nbwarn+1
c       on ne garde que la regle en ptstk-1, on perd celle en ptstk
      else
        if(eval(ptstk).eq.non) then
          call mark
          print*,'++++++ warning cas  b "faux" on ne sortira qu''en'
     +          ,' erreur +++'
          nbwarn=nbwarn+1
        endif
        tgoto(vrais(ptstk-1))=debut(ptstk)
        tgoto(erreur(ptstk-1))=erreur(ptstk)
        erreur(ptstk-1)=erreur(ptstk)
        eval(ptstk-1)=xet(eval(ptstk),eval(ptstk-1))
        if(faux(ptstk-1).ne.vrais(ptstk-1))then
c         a ....
          if(faux(ptstk).ne.vrais(ptstk))then
c           a b
            tgoto(faux(ptstk))=erreur(ptstk)
          endif
        else
c         *a ....
          faux(ptstk-1) = vrais(ptstk)
        endif
        vrais(ptstk-1)=vrais(ptstk)
      endif
      ptstk=ptstk-1
      if(ptstk.lt.0)then
        print*,'++++ erreur underflow de ptstk++++++'
        ptstk=0
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
2003  continue
c      aster a la suite vrais=faux
 
      if(eval(ptstk).eq.oui)then
        call mark
        print*,'++++++++++ warning cas *("vrais"), boucle infinie ++++'
        nbwarn=nbwarn+1
      endif
      eval(ptstk) = oui
      tgoto(faux(ptstk))=retrnt
      tgoto(vrais(ptstk))=debut(ptstk)
      vrais(ptstk)=faux(ptstk)
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
2004  continue
c      not (-) inverse le vrais et le debut-erreur
      eval(ptstk) = xnot(eval(ptstk))
      k=tgoto(vrais(ptstk))
      tgoto(vrais(ptstk))=tgoto(faux(ptstk))
      tgoto(faux(ptstk))=k
      k=vrais(ptstk)
      vrais(ptstk)=faux(ptstk)
      faux(ptstk)=k
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
2005  continue
c      egal
      tgoto(debut(ptstk-1))=debut(ptstk)
      debut(ptstk-1)=debut(ptstk)
      vrais(ptstk-1)=vrais(ptstk)
      erreur(ptstk-1)=erreur(ptstk)
      faux(ptstk-1) = faux(ptstk)
      eval(ptstk-1) = eval(ptstk)
      ptstk=ptstk-2
      if(ptstk.lt.0)then
        print*,'++++ erreur underflow de ptstk++++++'
        ptstk=0
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      goto 10000
c
21    continue
      goto 10000
c
22    continue
c      print*,'tete'
      if(ftete)then
        call mark
        print*,'++++++++++++++ tete de grammaire deja definie++++++++++'
        nbwarn=nbwarn+1
      else
        ftete=.true.
        tgoto(1)=valid(iadr)
        refid(iadr)=refid(iadr)+1
      endif
      goto 10000
c
23    continue
c      print*,'label'
      call dclid(ident,sizden,label,iadr,ires)
      if(affid(iadr))then
        call mark
        print*,'++++++++++++++ erreur label  deja affecte +++++++++++++'
        goto 9998
      endif
      valid(iadr)=debut(ptstk)
      affid(iadr)=.true.
      goto 10000
c
24    continue
c      print*,'gotonoscan'
      call dclid(ident,sizden,label,iadr,ires)
      refid(iadr)=refid(iadr)+1
      tgoto(debut(ptstk))=-iadr
      goto 10000
c
25    continue
c     generation de include pour le  scanner
      inscan =.true.
      goto 10000
c
26    continue
c      print*,'debug'
      if(type.eq.500)then
        if(sizden.gt.0)print*,'options de debug: "',ident(1:sizden),'"'
        do 26000 i=1,sizden
          if(ident(i:i).eq.' ')then
          elseif(ident(i:i).eq.'#')then
            dbug=.true.
          elseif(ident(i:i).eq.'$')then
            dbug1=.true.
          elseif(ident(i:i).eq.'|')then
            datas=.true.
          elseif(ident(i:i).eq.'*')then
            inscan=.true.
          elseif(ident(i:i).eq.'c'.or.ident(i:i).eq.'C')then
            lang='c'
            datas=.true.
            inscan=.true.
          elseif(ident(i:i).eq.'F'.or.ident(i:i).eq.'f')then
            lang='f'
            datas=.true.
            inscan=.true.
          else
            print*,'   warning: debug option inconnue: "',ident(i:i),'"'
          endif
26000   continue
      else
          if(type.eq.35)then
            dbug=.true.
          elseif(type.eq.36)then
            dbug1=.true.
          elseif(type.eq.42)then
            inscan=.true.
          elseif(type.eq.124)then
            datas=.true.
            lang='f'
          else
            print*,'    warning: debug option inconnue: ',type
          endif  
      endif
      goto 10000
c
27    continue
      goto 10000
c
28    continue
      goto 10000
c
29    continue
c      print*,'predicat utilisateur'
      ptstk=ptstk-1
      if(ptstk.lt.0)then
        print*,'++++ erreur underflow de ptstk++++++'
        ptstk=0
      endif
      ptoper=ptoper-1
      if(ptoper.lt.0)then
        print*,'++++ erreur underflow de ptoper++++++'
        ptoper=0
      endif
      iadr=iadtrm
      if(typid(iadr).eq.predic)then
        call mark
        print*,'++++++++++++++++++ erreur predicat deja affecte ++++'
        goto 9998
      else
        typid(iadr)=predic
        valid(iadr)=ival
      endif
      goto 10000
c
30    continue
c      print*,'scan'
      tscan(debut(ptstk))=scan
      goto 10000
c
31    continue
c      print*,'gotonoscan_no_term'
      call dclid(ident,sizden,noterm,iadr,ires)
      refid(iadr)=refid(iadr)+1
      tgoto(debut(ptstk))=-iadr
      goto 10000
c
32    continue
      goto 10000
c
33    continue
c      print*,'end'
8020  format(1x,'action         non affectee adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
8030  format(1x,'identificateur non affecte adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
8040  format(1x,'on affecte la valeur ',i5,' au mot_cle ',80a1)
8050  format(1x,'non_terminal   non affecte adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
8060  format(1x,'label          non affecte  adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
c
      if(dbug)call debug(nbrgls,elemen,act,tscan,tgoto)
c
c              resolution des references
c
      mxafct=mxafct+1
      do 6010 i=1,nbrgls
        if(act(i).lt.0)then
          if(affid(-act(i)))then
            act(i)=valid(-act(i))
          else
            n=nbcid(-act(i))
            ip=adrid(-act(i))
            write(*,8020)ip,n,(string(ip+k-1),k=1,n)
            nberr=nberr+1
          endif
        endif
        if(tgoto(i).lt.retrnf)then
          if(typid(-tgoto(i)).eq.label.or.typid(-tgoto(i)).eq.noterm)
     +    then
            if(affid(-tgoto(i)))then
              tgoto(i)=valid(-tgoto(i))
            else
              n=nbcid(-tgoto(i))
              ip=adrid(-tgoto(i))
              if(typid(-tgoto(i)).eq.label)then
                write(*,8060)ip,n,(string(ip+k-1),k=1,n)
              else
                write(*,8050)ip,n,(string(ip+k-1),k=1,n)
              endif
              nberr=nberr+1
            endif
          endif
        endif
        if(elemen(i).lt.0)then
          if(typid(-elemen(i)).eq.term)then
            if(affid(-elemen(i)))then
              elemen(i)=valid(-elemen(i))
            else
              n=nbcid(-elemen(i))
              ip=adrid(-elemen(i))
              write(*,8030)ip,n,(string(ip+k-1),k=1,n)
              nberr=nberr+1
            endif
          elseif(typid(-elemen(i)).eq.motcle)then
            if(affid(-elemen(i)))then
              elemen(i)=valid(-elemen(i))
            else
              n=nbcid(-elemen(i))
              ip=adrid(-elemen(i))
              write(*,8040)mxafct,(string(ip+k-1),k=1,n)
              valid(-elemen(i))=mxafct
              affid(-elemen(i))=.true.
              elemen(i)=valid(-elemen(i))
              mxafct=mxafct+1
            endif
          elseif(typid(-elemen(i)).eq.noterm)then
            if(affid(-elemen(i)))then
              elemen(i)=-valid(-elemen(i))
            else
              n=nbcid(-elemen(i))
              ip=adrid(-elemen(i))
              write(*,8050)ip,n,(string(ip+k-1),k=1,n)
              nberr=nberr+1
            endif
          elseif(typid(-elemen(i)).eq.-noterm)then
c           non terminal action (predicat utilisateur)
            if(affid(-elemen(i)))then
              act(i)=-valid(-elemen(i))
              elemen(i)=vide
            else
              n=nbcid(-elemen(i))
              ip=adrid(-elemen(i))
              write(*,8020)ip,n,(string(ip+k-1),k=1,n)
              nberr=nberr+1
            endif
          endif
        endif
c
6010  continue
 
c      verification des choses declarees et non utilisees
       print*,' '
       print*,' '
       do 7001 i=1,nbid
         n=nbcid(i)
         ip=adrid(i)
         if(typid(i).eq.term.and.refid(i).eq.0)then
              write(*,7010)ip,n,(string(ip+k-1),k=1,n)
         elseif(typid(i).eq.motcle.and.refid(i).eq.0)then
              write(*,7020)ip,n,(string(ip+k-1),k=1,n)
         elseif(typid(i).eq.noterm.and.refid(i).eq.0)then
              write(*,7030)ip,n,(string(ip+k-1),k=1,n)
         elseif(typid(i).eq.actioo.and.refid(i).eq.0)then
              write(*,7040)ip,n,(string(ip+k-1),k=1,n)
         elseif(typid(i).eq.label.and.refid(i).eq.0)then
              write(*,7050)ip,n,(string(ip+k-1),k=1,n)
         elseif(typid(i).eq.predic.and.refid(i).eq.0)then
              write(*,7060)ip,n,(string(ip+k-1),k=1,n)
         endif
7010  format(1x,'terminal       non utilise adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
7020  format(1x,'mot_cle        non utilise adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
7030  format(1x,'non_terminal   non utilise adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
7040  format(1x,'action         non utilisee adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
7050  format(1x,'label          non utilise  adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
7060  format(1x,'predicat       non utilise adrid=',i4,' nbcid=',i2,
     + '   string: ',80a1)
c
7001   continue
 
       if(.not.ftete)then
        print*,'++++++++++++++ tete de grammaire non definie++++++++++'
        nberr=nberr+1
       endif
       if(nberr.ne.0) then
        print *,' le nombre d''erreurs est non nul (',nberr,') '
        stop 'meta'
      endif
c-----------------------------------------------------------------
c     ouverture du fichier d'ecriture des mots_cles
      if(lang.eq.'c')then
        filscn=filana(1:ifilana-1)//'_mots_cles.hxx'
        fildat=filana(1:ifilana-1)//'_data.hxx'
      else
        filscn=filana(1:ifilana-1)//'_mots_cles.ins'
        fildat=filana(1:ifilana-1)//'_data.ins'
      endif
      if(inscan)then
        print *,' OPEN(FILE=',FILSCN,',FORM=FORMATTED)  FILSCN'
        open(3,file=filscn,form='formatted')
        call winscn(3,typid,valid,nbcid,string,adrid,nbid,lang)
        close(3)
      else
        print *,' OPEN(FILE=',FILCLE,',FORM=FORMATTED)   FILCLE'
        open(3,file=filcle,form='formatted')
        rewind 3
c       ecriture des mot_cles
c       on ecrit le format de lecture ecriture en premier
        ciden1='(1x,i9,1x,i2,1x,80a1)'
        write(3,*)ciden1
        do 6015 iadr=1,nbid
         if(typid(iadr).eq.motcle)then
           write(3,ciden1)valid(iadr),nbcid(iadr)
     +               ,(string(adrid(iadr)+i-1),i=1,nbcid(iadr))
         endif
6015    continue
c       fermeture du fichier d'ecriture des mots cles
        close (3)
      endif
c-----------------------------------------------------------------
c
       call optimi(nbrgls,elemen,act,tscan,tgoto)
c
c
c      print*,'=========listing du binaire genere============'
c      write(*,6011)i,elemen(i),act(i),tscan(i),tgoto(i)
c6011  format(1x,i4,' :',i6,i6,i4,i6)
c
      if(dbug1)call debug1(nbrgls,elemen,act,tscan,tgoto)
c
c        dump de ce que devra faire le scanner
       call dgscan
c
c     ouverture du fichier d'ecriture des data formatees
      open(3,file=fildata,form='formatted')
      write (3,*) nbrgls
      do i=1,nbrgls
        write(3,*)elemen(i),act(i),tgoto(i),tscan(i)
      enddo    
      close(3)

      if(datas)then
        if (lang.eq.'f') then
         fildat = filana(1:ifilana-1)//'_datas.ins'
        else
         fildat = filana(1:ifilana-1)//'_ana.hxx'
        endif
c       ouverture du fichier d'ecriture des datas fortran
        open(3,file=fildat,form='formatted')
        if(lang.eq.'f') then
        write(3,6022)
6022    format('c     ===========datas du binaire genere============')
        write(3,*)'       integer maxrgl'
        write(3,7019) nbrgls
7019    format(6x,'       parameter (maxrgl=',i4,')')
        write (3,6019)
6019    format (6x,'integer elemen(maxrgl),act(maxrgl),tgoto(maxrgl),'
     +                  ,'tscan(maxrgl)')
        i1=1
6020    continue
        if(i1.le.nbrgls) then
         i2=min(i1+227,nbrgls)
         i3=i1+1
       write(3,6021) 'elemen' ,i1,i2,elemen(i1),(',',elemen(i),i=i3,i2)
       write(3,'(5x,''&   /'')')
       write(3,6021) 'act'    ,i1,i2,   act(i1),(',',act   (i),i=i3,i2)
       write(3,'(5x,''&   /'')')
       write(3,6021) 'tgoto'  ,i1,i2, tgoto(i1),(',',tgoto (i),i=i3,i2)
       write(3,'(5x,''&   /'')')
       write(3,6021) 'tscan'  ,i1,i2, tscan(i1),(',',tscan (i),i=i3,i2)
       write(3,'(5x,''&   /'')')
         i1=i1+228
         goto 6020
        endif
6021    format(6x,'data (', a6 , '(i),i=',i4,',',i4,')  /' ,i4,6(a1,i4)
     +       ,  17 (/5x,'&',13(a1,i4)) )
c       fermeture du fichier d'ecriture des datas fortran
        else
        write(3,*) 'const int nbregles = ',nbrgls +1,';'
        write(3,*) 'static int element [nbregles] = {0'
        write(3,'((6x,10(a,i5)))') (',',elemen(i),i=1,nbrgls)
        write(3,*) '      }; // le champ de test '

        write(3,*) 'static int nuaction [nbregles] = {0'
        write(3,'((6x,10(a,i5)))') (',',act(i),i=1,nbrgls)
        write(3,*) '      }; // le champ du numero d''action  '

        write(3,*) 'static int tgoto [nbregles] = {1'
        write(3,'((6x,10(a,i5)))') (',',tgoto(i),i=1,nbrgls)
        write(3,*) '      }; // le champ de goto '

        write(3,*) 'static int tscan [nbregles] = {0'
        write(3,'((6x,10(a,i5)))') (',',1-tscan(i),i=1,nbrgls)
        write(3,*) '      }; // le champ de scan 0 => pas de scan '

        endif
        close(3)
      else
c       ouverture du fichier d'ecriture des tables d'analyse
cx        open(3,file=filana,form='UNFORMATTED',recl=4*nbrgls)
        open(3,file=filana,form='UNFORMATTED')
        print*,'ecriture binaire des tables d''analyse'
        write(3)nbrgls
        write(3)(elemen(i),i=1,nbrgls)
        write(3)(act(i)   ,i=1,nbrgls)
        write(3)(tgoto(i) ,i=1,nbrgls)
        write(3)(tscan(i) ,i=1,nbrgls)
c       fermeture du fichier des tables d'analyse
        close (3)
      endif
      print*,'        nombre de regles generees ',nbrgls
      print*,'        nombre d''erreurs ',nberr
      print*,'        nombre de warnings',nbwarn
      print*,'...................  c''est fini.......................'
      if(dbug)then
      print*,'------ image de l''utilisation des tables de h_code -----'
      do 7845 i=0,mxhcod
        ciden1=' '
        j=0
        k=htable(i)
7854    continue
        if(k.ne.nul)then
          j=min(j+1,80)
          ciden1(j:j)='*'
          if(linkid(k).ne.nul)then
            k=linkid(k)
            goto 7854
          endif
        endif
        if(j.ne.0)then
          write(*,8754)i,ciden1
8754      format(i3,':',a80)
        endif
7845  continue
      endif
      stop 'meta'
c
c
10000 continue
      if(ptstk.gt.mxval-3) then
        print *,' fatal erreur  '
        print *,' overflow -> augementer mxval  ',mxval
        stop 'meta'
      end if
      if(ptoper.gt.mxoper-3) then
        print *,' fatal erreur  '
        print *,' overflow -> augementer mxoper ',mxoper
        stop 'meta'
      end if
      if(nbrgls.gt.mxregl-3) then
        print *,' fatal erreur  '
        print *,' overflow -> augementer mxregl ',mxregl
        stop 'meta'
      end if
      action=0
      return
c
c
9000  continue
c     erreurs
      call mark
      i=iact-9000
      goto(9001,9002,9003,9004,9005,9006,9007,9008,9009
     + ,9010,9011,9012,9013),i
9001  continue
      print*,'+++++++++++++++erreur:on attendait / ++++++++++++++++++++'
      goto 9998
9002  continue
      print*,'+++++++++++++++erreur pas de point-virgule ++++++++++++++'
      goto 9998
9003  continue
      print*,'+++++++++++++++erreur:on attendait \\ ++++++++++++++++++'
      goto 9998
9004  continue
      print*,'+++++++++++++++erreur: manque identificateur ++++++++++++'
      goto 9998
9005  continue
       print*,'+++++++++++++++erreur de syntaxe +++++++++++++++++++++++'
      goto 9998
9006  continue
      print*,'+++++++++++++++erreur:on attendait ] ++++++++++++++++++++'
      goto 9998
9007  continue
      print*,'+++++++++++++++erreur:on attendait une expression +++++++'
      goto 9998
9008  continue
      print*,'+++++++++++++++erreur:on attendait > ++++++++++++++++++++'
      goto 9998
9009  continue
      print*,'+++++++++++++++erreur:on attendait = ++++++++++++++++++++'
      goto 9998
9010  continue
      print*,'+++++++++++++++erreur:on attendait un nombre+++++++++++++'
      goto 9998
9011  continue
      print*,'+++++++++++++++erreur:on attendait '' +++++++++++++++++++'
      goto 9998
9012  continue
      print*,'+++++++++++++++erreur: on attendait ) +++++++++++++++++++'
      goto 9998
9013  continue
c     raz des piles
      ptstk=0
      ptoper=0
      factio=.false.
      action=1
      return
9998  continue
      nberr=nberr+1
      action=1
      return
c
      end
c-----------------------------------------------------------------------
      integer function hcode(string,nbcar)
      character*(*) string
      integer nbcar
c
c     calcul le h_code de string
c
      integer i,h
 
      h=nbcar
      do 1 i=1,nbcar
        h=h+ichar(string(i:i))
1     continue
      hcode=mod(h,256)
      return
      end
c-----------------------------------------------------------------------
      subroutine dclid(iden,sizden,type,adridn,ires)
      integer sizden,adridn,type,ires
      character iden*256
c
c     en entree: nom de l'id dans iden
c                sizden = nombre de caracteres de iden
c                type = type de l'identificateur a declarer
c     en sortie: renvoie dans adridn son adresse dans les piles:
c                           valid typid nbcid adrid
c                   ires=0 si iden etait deja declare
c                   ires=1 si iden n'etait pas deja declare
c
c
c
      parameter(mxid=1000,mxcara=20000)
      common/identi/nbid,nbcar,valid(mxid),nbcid(mxid),typid(mxid)
     +             ,adrid(mxid),affid(mxid),refid(mxid),linkid(mxid)
      integer nbid,nbcar,valid,nbcid,typid,adrid,refid,linkid
      logical affid
c
c
      integer mxhcod,nul
      parameter(mxhcod=255,nul=-1)
      integer htable
      common/hhcode/htable(0:mxhcod)
c     htable table de h_code, pointe sur linkid,adrid,...
      external hcode
      integer hcode
c
      common/idntic/string
      character string(mxcara)*1
c
c      valid=valeur de l'identificateur
c      nbcid=nombre de caracteres de l'identificateur
c      typid=type de l'identificateur
c              1=non terminal  valid=adresse dans tables de generations
c              2=terminal      valid=valeur  du terminal
c              3=action        valid=numero d'action
c              4=motcle        valid=valeur du motcle
c              5=label         valid=adresse dans tables de generations
c              6=1 caractere  valid=valeur du caractere
c      adrid=adresse dans string du debut de l'identificateur
c      string=ensemble des identificateurs en caracteres
c      nbid=nombre d'identificateurs presents
c      nbcar=nombre de caracteres occupes dans string
c
      integer new,old
      parameter(new=1,old=0)
c
      i=hcode(iden,sizden)
      ih=i
      if(htable(i).ne.nul)then
        i=htable(i)
10      continue
        if(abs(typid(i)).eq.type)then
          if(nbcid(i).eq.sizden)then
            do 2 j=1,sizden
              if(string(adrid(i)+j-1).ne.iden(j:j))goto 11
2           continue
c           on a trouver cet identificateur
            ires=old
            adridn=i
            return
          endif
        endif
11      continue
c       collision suivante
        if(linkid(i).ne.nul)then
          i=linkid(i)
          goto 10
        endif
      endif
c     on n'a pas trouver cet identificateur on le cree
      nbid=nbid+1
      if(nbid.gt.mxid)then
        print*,'trop d"identificateurs ',mxid
        stop 'meta'
      endif
      if(nbcar+sizden.gt.mxcara)then
        print*,'trop de caracteres dans string ',mxcara
        stop 'meta'
      endif
      ires=new
      adridn=nbid
c     recopi iden dans string
      do 3 i=1,sizden
        string(nbcar+i)=iden(i:i)
3     continue
      affid(adridn)=.false.
      typid(adridn)=type
      adrid(adridn)=nbcar+1
      nbcar=nbcar+sizden
      nbcid(adridn)=sizden
      valid(adridn)=-1
c     insertion en table de h_code et collision en tete
      linkid(adridn)=htable(ih)
      htable(ih)=adridn
      return
      end
c----------------------------------------------------------------
      subroutine debug(nbrgls,elemen,act,tscan,tgoto)
c
      parameter(mxregl=9999)
c      4 tables de generations
      integer elemen(mxregl),act(mxregl),tgoto(mxregl)
     +       ,tscan(mxregl)
c      nombre de regles generees
      integer nbrgls
c
c      commons de la declaration des identificateurs
c
c     mxid=nombre maxi d'id (actions,terminaux,mots_cles,non_terminaux)
      parameter(mxid=1000,mxcara=20000)
      common/identi/nbid,nbcar,valid(mxid),nbcid(mxid),typid(mxid)
     +             ,adrid(mxid),affid(mxid),refid(mxid),linkid(mxid)
      integer nbid,nbcar,valid,nbcid,typid,adrid,refid,linkid
      logical affid
c
      common/idntic/string
      character string(mxcara)*1
c
c      valid=valeur de l'identificateur
c      nbcid=nombre de caracteres de l'identificateur
c      typid=type de l'identificateur
c              1=non terminal valid=adresse dans les tables de generatio
c              2=terminal     valid=valeur  du terminal
c              3=action       valid=numero d'action
c              4=motcle       valid=valeur du mot cle
c              5=label         valid=adresse dans tables de generations
c              6=1 caractere  valid=valeur du caractere
c      adrid=adresse dans string du debut de l'identificateur
c      string=ensemble des identificateurs en caracteres
c      nbid=nombre d'identificateurs presents
c      nbcar=nombre de caracteres occupes dans string
c
c              debug formel  du genere
c        ici: elemen >=0 valeur (terminal/caractere)
c                    < 0 - adresse du non_terminal ou du terminal
c                                      dans valid,adrid,...
c                               (valid)=adresse du non_terminal dans ele
c             act    >=0 valeur de l'action
c                    < 0 -adresse dans valid,adrid,.....
c
      integer noterm,term,actioo,motcle,label
      parameter(noterm=1,term=2,actioo=3,motcle=4,label=5)
c
      integer scan,noscan,retrnt,retrnf
      parameter(scan=0,noscan=1,retrnt=0,retrnf=-1)
c
c
8000  format(1x,i4,' = ',i4,'   @',i4,'    scan goto',i4)
8001  format(1x,i4,' = ',i4,'   @',i4,' no_scan goto',i4)
8002  format(1x,i4,' = ',i4,'   @',i4,'    scan returnt')
8003  format(1x,i4,' = ',i4,'   @',i4,'    scan returnf')
8004  format(1x,i4,' = ',i4,'   @',i4,' no_scan returnt')
8005  format(1x,i4,' = ',i4,'   @',i4,' no_scan returnf')
8010  format(1x,i4,' = <',i4,'> @',i4,'    scan goto',i4)
8011  format(1x,i4,' = <',i4,'> @',i4,' no_scan goto',i4)
8012  format(1x,i4,' = <',i4,'> @',i4,'    scan returnt')
8013  format(1x,i4,' = <',i4,'> @',i4,'    scan returnf')
8014  format(1x,i4,' = <',i4,'> @',i4,' no_scan returnt')
8015  format(1x,i4,' = <',i4,'> @',i4,' no_scan returnf')
c
8060  format(1x,'typid=',i2,' valid=',i4,' nbcid=',i2,' adrid=',i4
     +,' string: ',80a1)
c
c
      print*,' '
      print*,'===================== debug ======================'
      print*,' '
c
      print*,'                 contenu des tables de declaration'
      print*,'         typid=1    non_terminal'
      print*,'         typid=-1   predicat'
      print*,'         typid=2    terminal'
      print*,'         typid=3    action'
      print*,'         typid=4    mot_cle'
      print*,'         typid=5    label'
      do 6020 i=2,nbid
      write(*,8060)typid(i),valid(i),nbcid(i),adrid(i),
     +  (string(adrid(i)+j-1),j=1,nbcid(i))
6020  continue
c
      print*,'                interpretation symbolique du genere'
      do 6001 i=1,nbrgls
      ielm=elemen(i)
      iac=act(i)
      if(iac.lt.0)iac=valid(-act(i))
      igoto=tgoto(i)
      if(igoto.lt.retrnf)igoto=valid(-tgoto(i))
6002  continue
      if(ielm.ge.0)then
        if(tscan(i).eq.scan)then
          if(igoto.eq.retrnt)write(*,8002)i,ielm,iac
          if(igoto.eq.retrnf)write(*,8003)i,ielm,iac
          if(igoto.gt.0)write(*,8000)i,ielm,iac
     +                                  ,igoto
        else
          if(igoto.eq.retrnt)write(*,8004)i,ielm,iac
          if(igoto.eq.retrnf)write(*,8005)i,ielm,iac
          if(igoto.gt.0)write(*,8001)i,ielm,iac
     +                                  ,igoto
        endif
      else
        ia=valid(-ielm)
        if(typid(-ielm).eq.term)then
          ielm=ia
          goto 6002
        endif
        if(tscan(i).eq.scan)then
          if(igoto.eq.retrnt)write(*,8012)i,ia
     +      ,iac
          if(igoto.eq.retrnf)write(*,8013)i,ia
     +      ,iac
          if(igoto.gt.0)write(*,8010)i,ia
     +      ,iac,igoto
        else
          if(igoto.eq.retrnt)write(*,8014)i,ia
     +      ,iac
          if(igoto.eq.retrnf)write(*,8015)i,ia
     +      ,iac
          if(igoto.gt.0)write(*,8011)i,ia
     +      ,iac,igoto
        endif
      endif
6001  continue
      return
      end
c----------------------------------------------------------------
      subroutine debug1(nbrgls,elemen,act,tscan,tgoto)
c
      parameter(mxregl=9999)
c      4 tables de generations
      integer elemen(mxregl),act(mxregl),tgoto(mxregl)
     +       ,tscan(mxregl)
c      nombre de regles generees
      integer nbrgls
c
c
      integer noterm,term,actioo,motcle,label
      parameter(noterm=1,term=2,actioo=3,motcle=4,label=5)
c
      integer scan,noscan,retrnt,retrnf
      parameter(scan=0,noscan=1,retrnt=0,retrnf=-1)
c
c
8000  format(1x,i4,' = ',i4,'   @',i4,'    scan goto',i4)
8001  format(1x,i4,' = ',i4,'   @',i4,' no_scan goto',i4)
8002  format(1x,i4,' = ',i4,'   @',i4,'    scan returnt')
8003  format(1x,i4,' = ',i4,'   @',i4,'    scan returnf')
8004  format(1x,i4,' = ',i4,'   @',i4,' no_scan returnt')
8005  format(1x,i4,' = ',i4,'   @',i4,' no_scan returnf')
8010  format(1x,i4,' = <',i4,'> @',i4,'    scan goto',i4)
8011  format(1x,i4,' = <',i4,'> @',i4,' no_scan goto',i4)
8012  format(1x,i4,' = <',i4,'> @',i4,'    scan returnt')
8013  format(1x,i4,' = <',i4,'> @',i4,'    scan returnf')
8014  format(1x,i4,' = <',i4,'> @',i4,' no_scan returnt')
8015  format(1x,i4,' = <',i4,'> @',i4,' no_scan returnf')
c
c
c
      print*,' '
      print*,'===================== debug1 ======================'
      print*,' '
c
c
      print*,'                interpretation symbolique du genere'
      do 6001 i=1,nbrgls
      ielm=elemen(i)
      iac=act(i)
      if(ielm.ge.0)then
6002    continue
        if(tscan(i).eq.scan)then
          if(tgoto(i).eq.retrnt)then
            write(*,8002)i,ielm,iac
          elseif(tgoto(i).eq.retrnf)then
            write(*,8003)i,ielm,iac
          elseif(tgoto(i).gt.0)then
            write(*,8000)i,ielm,iac,tgoto(i)
          else
            write(*,8000)i,ielm,iac,tgoto(i)
            print*,'++++++++ erreur goto faux +++++++'
          endif
        else
          if(tgoto(i).eq.retrnt)then
            write(*,8004)i,ielm,iac
          elseif(tgoto(i).eq.retrnf)then
            write(*,8005)i,ielm,iac
          elseif(tgoto(i).gt.0)then
            write(*,8001)i,ielm,iac,tgoto(i)
          else
            write(*,8001)i,ielm,iac,tgoto(i)
            print*,'++++++++ erreur goto faux +++++++'
          endif
        endif
      else
        ia=-ielm
        if(tscan(i).eq.scan)then
          if(tgoto(i).eq.retrnt)then
            write(*,8012)i,ia,iac
          elseif(tgoto(i).eq.retrnf)then
            write(*,8013)i,ia,iac
          elseif(tgoto(i).gt.0)then
            write(*,8010)i,ia,iac,tgoto(i)
          else
            write(*,8010)i,ia,iac,tgoto(i)
            print*,'++++++++ erreur goto faux +++++++'
          endif
        else
          if(tgoto(i).eq.retrnt)then
            write(*,8014)i,ia,iac
          elseif(tgoto(i).eq.retrnf)then
            write(*,8015)i,ia,iac
          elseif(tgoto(i).gt.0)then
            write(*,8011)i,ia,iac,tgoto(i)
          else
            write(*,8011)i,ia,iac,tgoto(i)
            print*,'++++++++ erreur goto faux +++++++'
          endif
        endif
      endif
6001  continue
      return
      end
 
c----------------------------------------------------------------
      subroutine optimi(nbrgls,elemen,act,tscan,tgoto)
c
      parameter(mxregl=9999)
c      4 tables de generations
      integer elemen(mxregl),act(mxregl),tgoto(mxregl)
     +       ,tscan(mxregl)
c      nombre de regles generees
      integer nbrgls
c
c       flag les regles utilisees
       logical flag(mxregl),modifs
       integer count(mxregl),tas(mxregl)
       equivalence(count(1),flag(1))
c
      integer scan,noscan,retrnt,retrnf,vide
      parameter(scan=0,noscan=1,retrnt=0,retrnf=-1,vide=0)
c
c
      print*,' '
      print*,'============ optimisation du code genere================'
      print*,' '
      print*,' avant optimisation, nombre de regles generees:',nbrgls
      print*,' '
      call tasseg(elemen,act,tscan,tgoto,nbrgls,count,tas)
c      print *,' ---------- apres 1 tasse :',nbrgls
c      call debug1(nbrgls,elemen,act,tscan,tgoto)
c
999   continue
      modifs=.false.
 
c      print*,' il reste',nbrgls,' regles'
c      call debug1(nbrgls,elemen,act,tscan,tgoto)
c
c      print*,' '
c      print*,' reduit les regles de relais  de type 1'
c      print*,' i:   ........................  goto n '
c      print*,' n:   elemen(n)=0,act(n)=0,scan(n)=noscan,goto m'
c      print*,'                                  ou return(t/f)'
c      print*,'devient: i:   ................  goto m '
c      print*,'                         ou return(t/f)'
c      print*,' '
c
      i=1
2     continue
      if(i.le.nbrgls)then
        if(tgoto(i).gt.0)then
          n=tgoto(i)
          if(elemen(n).eq.vide.and.act(n).eq.vide
     +       .and.tscan(n).eq.noscan.and.tgoto(n).ge.retrnf)then
             tgoto(i)=tgoto(n)
             modifs=.true.
             goto 2
           endif
        endif
        i=i+1
        goto 2
      endif
c      call debug1(nbrgls,elemen,act,tscan,tgoto)
c
c
c      print*,' '
c      print*,' reduit les regles de relais  de type 2'
c      print*,' i:   ....................,scan(i)=noscan,goto n '
c      print*,' n:   elemen(n)=0,act(n)=0,scan(n)=scan  ,goto m'
c      print*,'                                  ou return(t/f)'
c      print*,'devient: i:   ............,scan(i)=scan,goto m '
c      print*,'                         ou return(t/f)'
c      print*,' '
c
      i=1
6     continue
      if(i.le.nbrgls)then
        if(tscan(i).eq.noscan.and.tgoto(i).gt.0)then
          n=tgoto(i)
          if(elemen(n).eq.vide.and.act(n).eq.vide
     +       .and.tscan(n).eq.scan.and.tgoto(n).ge.retrnf)then
             tscan(i)=scan
             tgoto(i)=tgoto(n)
             modifs=.true.
             goto 6
           endif
        endif
        i=i+1
        goto 6
      endif
c      call debug1(nbrgls,elemen,act,tscan,tgoto)
c
c      print*,' '
c      print*,' reduit les regles de relais sur une action '
c      print*,'      (remontee des actions'
c      print*,' i:   ...........,act(i)=0,scan(i)=noscan,goto n '
c      print*,' n:   elemen(n)=0,act(n)=p,scan(n)=noscan,goto m'
c      print*,'                                  ou return(t/f)'
c      print*,'        avec p>=0'
c      print*,'devient: i:   ....,act(i)=p,........  goto m '
c      print*,'                         ou return(t/f)'
c      print*,' '
c
      i=1
4     continue
      if(i.le.nbrgls)then
        if(act(i).eq.0.and.tgoto(i).gt.0.and.tscan(i).eq.noscan)then
          n=tgoto(i)
          if(elemen(n).eq.vide.and.act(n).ge.vide
     +       .and.tscan(n).eq.noscan.and.tgoto(n).ge.retrnf)then
             act(i)=act(n)
             tgoto(i)=tgoto(n)
             modifs=.true.
             goto 4
          endif
        endif
        i=i+1
        goto 4
      endif
c      call debug1(nbrgls,elemen,act,tscan,tgoto)
      if(modifs) then
        call tasseg(elemen,act,tscan,tgoto,nbrgls,count,tas)
      endif
      print*,' il reste',nbrgls,' regles'
c     call debug1(nbrgls,elemen,act,tscan,tgoto)
c
c
c      boucle jusqu'a ce qu'il n'y ait plus de modifs
      if(modifs)goto 999
c
      print*,' '
      print*,' apres optimisation, nombre de regles generees:',nbrgls
      print*,' '
 
      return
      end
c----------------------------------------------------------------
      subroutine tasseg(e,a,s,g,n,k,p)
      integer n,e(n),a(n),s(n),g(n),k(n),p(n)
      integer i,j,pt,ni,rgl,newrgl,ccc,npass
      integer vide
      parameter(vide=0)
c
      integer noterm,term,actioo,motcle,label,predic
      parameter(noterm=1,term=2,actioo=3,motcle=4,label=5)
      parameter(predic=-noterm)
c
      integer scan,noscan,retrnt,retrnf
      parameter(scan=0,noscan=1,retrnt=0,retrnf=-1)
      do 5 i=1,n
5      k(i)=0
      ni = 1
      p(ni)=1
      k(p(ni))=1
10    continue
      if(ni.gt.0) then
        rgl = p(ni)
        newrgl = 0
        k(rgl)=k(rgl)+1
        if(k(rgl).eq.2) then
c         goto
          if(g(rgl).gt.0) newrgl = g(rgl)
        elseif(k(rgl).eq.3) then
c         $+1
          if(e(rgl).ne.0.or.a(rgl).lt.0) newrgl=rgl+1
        elseif(k(rgl).eq.4) then
c         element
          if(e(rgl).lt.0) newrgl= -e(rgl)
        else
          ni=ni-1
          goto 10
        endif
        if(newrgl.gt.0) then
          if(k(rgl).ne.3) then
c           on resout tous les goto de relais
12          continue
            if(    s(newrgl).eq.noscan
     +         .and. a(newrgl).eq.vide
     +         .and. e(newrgl).eq.vide
     +         .and. g(newrgl).gt.0    ) then
              newrgl = g(newrgl)
              goto 12
            endif
c           on update
            if(k(rgl).eq.2) then
              g(rgl) = newrgl
            elseif(k(rgl).eq.4) then
              e(rgl) = -newrgl
            endif
          endif
          if(k(newrgl).eq.0) then
            ni = ni +1
            p(ni) =newrgl
            k(newrgl) = 1
          endif
        endif
        goto 10
      endif
      npass = 0
15    continue
      npass = npass + 1
      j = 0
      do 20 i=1,n
       if(k(i).gt.0) then
         j=j+1
         k(i)=j
         e(j)=e(i)
         a(j)=a(i)
         s(j)=s(i)
         g(j)=g(i)
       endif
20    continue
      n = j
      do 30 i=1,n
       if(e(i).lt.0) e(i)=-k(-e(i))
       if(g(i).gt.0) g(i)=k(g(i))
30    continue
      ccc = 0
      do 40 i=1,n
       if(      g(i).eq.i+1
     +    .and. s(i).eq.noscan
     +    .and. a(i).eq.vide
     +    .and. e(i).eq.vide ) then
          ccc = 1
          k(i)=-i-1
       else
          k(i)=i
       endif
40    continue
      if(ccc.eq.0) then
c        print *,' tasseg : nb de passe =',npass
        return
      endif
      do 50 i=1,n
       if(g(i).gt.0) then
         if(k(g(i)).lt.0) g(i)=-k(g(i))
         if(e(i).lt.0) then
           if(k(-e(i)).lt.0) e(i)=k(-e(i))
         endif
       endif
50    continue
      goto  15
      end
c----------------------------------------------------------------
      subroutine dgscan
c
c
c      commons de la declaration des identificateurs
c
c     mxid=nombre maxi d'id (actions,terminaux,mots_cles,non_terminaux)
      parameter(mxid=1000,mxcara=20000)
      common/identi/nbid,nbcar,valid(mxid),nbcid(mxid),typid(mxid)
     +             ,adrid(mxid),affid(mxid),refid(mxid),linkid(mxid)
      integer nbid,nbcar,valid,nbcid,typid,adrid,refid,linkid
      logical affid
c
      common/idntic/string
      character string(mxcara)*1
c
c      valid=valeur de l'identificateur
c      nbcid=nombre de caracteres de l'identificateur
c      typid=type de l'identificateur
c              1=non terminal valid=adresse dans les tables de generatio
c              2=terminal     valid=valeur  du terminal
c              3=action       valid=numero d'action
c              4=motcle       valid=valeur du mot cle
c              5=label        valid=adresse dans tables de generations
c              6=1 caractere  valid=valeur du caractere
c      adrid=adresse dans string du debut de l'identificateur
c      string=ensemble des identificateurs en caracteres
c      nbid=nombre d'identificateurs presents
c      nbcar=nombre de caracteres occupes dans string
c
      integer noterm,term,actioo,motcle,label
      parameter(noterm=1,term=2,actioo=3,motcle=4,label=5)
c
c
c
      print*,' '
      print*,'============ ce que devra faire le scanner  ============='
      print*,' '
c
1001      format(1x,i4,3x,80a1)
c
      print*,' '
      print*,'    terminaux devant etre traites par le scanner'
      print*,' '
      do 1 i=2,nbid
        if(typid(i).eq.term.and.affid(i))then
          write(*,1001)valid(i),(string(adrid(i)+j-1),j=1,nbcid(i))
        endif
1     continue
      print*,' '
      print*,'  mots cles devant etre detectes par le scanner'
      print*,' '
      do 2 i=2,nbid
        if(typid(i).eq.motcle.and.affid(i).and.nbcid(i).gt.1)then
          write(*,1001)valid(i),(string(adrid(i)+j-1),j=1,nbcid(i))
        endif
2     continue
      print*,' '
      print*,'  terminaux de un caractere devant etre detectes',
     +  ' par le scanner'
      print*,' '
      do 3 i=2,nbid
        if(typid(i).eq.motcle.and.affid(i).and.nbcid(i).eq.1)then
          write(*,1001)valid(i),string(adrid(i))
        endif
3     continue
      return
      end
      subroutine mark
      common/ident/ptbuf,ival,sizden
      integer ptbuf,ival,sizden
      print 9999,(' ',i=1,ptbuf-1),'|'
9999  format(' ..bogue..',256a1)
      end
c-----------------------------------------------------------------------
      subroutine winscn(iout,typ,val,nbc,cles,adr,nbcls1,lang)
c
      integer noterm,term,actioo,motcle,label,predic
      parameter(noterm=1,term=2,actioo=3,motcle=4,label=5)
c
      character*1 specia*300,lang
      integer valspc(256)
      integer nbspc
c     tableau des valeur des mots cles
      integer val(nbcls1)
c     tableau des types
      integer typ(nbcls1)
c     tableau des nombre de carac des mots cles
      integer nbc(nbcls1)
c     tableau des caracteres des mots cles
      character cles(*)*1
c     tableau des adresses de debut du mot cle dans cles
      integer adr(nbcls1)
c     nombre de mots cles
      integer nbcles,ptcles,nbcls1
c
      integer i,i1,i2,i3,j,k,l,nf4,ptb1,imprim,ival,j1,j2,iout
      imprim=5
c
      nbspc=0
      nnspc=0
      ptcles =0
      nbcles =0
      do 10 i=1,nbcls1
        j=adr(i)
        if( typ(i).eq.motcle) then
          if( nbc(i).eq.1.
     +     .and..not.(lle(cles(j),'z').and.lge(cles(j),'a'))
     +     .and..not.(lle(cles(j),'Z').and.lge(cles(j),'A'))
     +     )then
            nbspc=nbspc+1
            nnspc=nnspc+1
            if(nbspc.gt.256)then
               write (imprim,*)'trops de speciaux '
               stop
            endif
            specia(nnspc:nnspc)=cles(j)
            if((cles(j).eq.'\\'.or.cles(j).eq.'?'.or.cles(j).eq.''''.or.
     +         cles(j).eq.'"').and.lang.eq.'c') then
              specia(nnspc:nnspc)='\\'
              nnspc=nnspc+1
              specia(nnspc:nnspc)=cles(j)
            endif
            if (cles(j).eq.''''.and.lang.eq.'f') then
              nnspc=nnspc+1
              specia(nnspc:nnspc)=cles(j)
            endif

            valspc(nbspc)=val(i)
c           write (imprim, *)' special :',specia(nbspc:nbspc),' '
c     &                      ,valspc(nbspc)
            nbc(i)=-nbc(i)
          else
            nbcles = nbcles+1
            ptcles=ptcles+nbc(i)
          endif
        else
          nbc(i)=-nbc(i)
        endif
10    continue
      print *,' debut de generation nbcles=',nbcles
      if(lang.eq.'f')then
        write (iout,'(6x,a)') 'integer nbcles,nbspc'
        write (iout,'(6x,a,i4,a,i2,a)') 'parameter (nbcles=',nbcles
     +                                ,',nbspc=',nbspc,')'
        write (iout,'(6x,a,i2 )' ) 'character specia*',nbspc
        write (iout,'(6x,a,i2,a)') 'integer valspc(',nbspc,')'
        write (iout,'(6x,a)') 'integer adr(nbcles),nbc(nbcles)'
     +                     //',val(nbcles),chc(nbcles)'
        write (iout,'(6x,a,i4,a)') 'character*1 cles(',ptcles,')'
        write (iout,'(6x,a,a,a)')    'data specia /''',specia(1:nnspc)
     +                        ,'''/'
      else
        write (iout,'(a,i4,a)')
     +     'const int nbcles= ',nbcles,'; // nombre de mots cles'
        write (iout,'(a,i4,a)')
     +    'const int nbspc= ',nbspc,'; // nombre de caracteres speciaux'
        write (iout,'(a)' )
     +    'static char* specia="'//specia(1:nnspc)
     +       //'"; // caracteres speciaux'
        write (iout,'(a,i2,a,i5)')
     +     'static int valspc[',nbspc,'] = {',valspc(1)
        write (iout,'((6x,10(a,i4)))')(',',valspc(i),i=2,nbspc)
        write (iout,'(6x,a)')'}; // valeurs des caracteres speciaux'
        write (iout,'(a)')'static int val[nbcles] = {'
        k=0
        do i=1,nbcls1
         if (nbc(i).gt.0) then
            k = k + 1
            if(k.eq.1) then 
              write(iout,'(7x,i5,$)') val(i)
            else
              write(iout,'(a,i5,$))') ',',val(i)
            endif
            if (mod(k,10).eq.0) write(iout,'(/,6x,$)')
         endif
        enddo
        write(iout,'(a)')'}; // valeurs associees aux mots cles'
        write (iout,'(a)')
     +   'static char* cles[nbcles] = {'
        k=0
        do i=1,nbcls1
         if (nbc(i).gt.0) then
          if(k.eq.0) then
            write(iout,'(6x,255a)') 
     +         '   "',(cles(adr(i)+j),j=0,nbc(i)-1),'"'
         else
            write(iout,'(6x,255a)') 
     +         ' , "',(cles(adr(i)+j),j=0,nbc(i)-1),'"'
         endif
           k=k+1
         endif
        enddo
        write(iout,'(6x,a)')'}; // tableau des caracteres des mots cles'
        return
      endif
 
      i1=1
20    continue
      if(i1.le.nbspc) then
        i2=min(i1+227,nbspc)
        i3=i1+1
        if(lang.eq.'f')then
          write(iout,6021) 'valspc' ,i1,i2,valspc(i1)
     +                   ,(',',valspc(i),i=i3,i2)
          write(iout,'(5x,''&   /'')')
        endif
        i1=i1+228
        goto 20
      endif
      i1=1
      ival=1
      j1 = 1
30    continue
      j = 0
31    continue
      if(i1.le.nbcls1) then
        if(nbc(i1).gt.0) then
         j=j+1
         valspc(j)=i1
        endif
        i1=i1+1
        if(j.lt.228) goto 31
      endif
      j2 = j1 + j -1
      if(j1.le.j2)then
       if(lang.eq.'f')then
        write(iout,6021) 'val' ,j1,j2,val(valspc(1))
     +                   ,(',',val(valspc(i)),i=2,j)
        write(iout,'(5x,''&   /'')')
        write(iout,6021) 'nbc' ,j1,j2,nbc(valspc(1))
     +                   ,(',',nbc(valspc(i)),i=2,j)
        write(iout,'(5x,''&   /'')')
        do 40 i=1,j
          k=nbc(valspc(i))
          valspc(i) = ival
          ival = ival + k
40      continue
        write(iout,6021) 'adr' ,j1,j2,valspc(1)
     +                   ,(',',valspc(i),i=2,j)
        write(iout,'(5x,''&   /'')')
       endif
      endif
      j1=j1+j
      if(j.eq.228) goto 30
      i1=1
      j2=1
      j1 = 1
50    continue
      j=0
51    continue
      if(i1.le.nbcls1) then
        do 60 i=j2,nbc(i1)
         if(j.lt.228) then
           j=j+1
           specia(j:j)=cles(adr(i1)+i-1)
         else
           j2=i
           goto 70
         endif
60      continue
        j2 = 1
        nbc(i1)=abs(nbc(i1))
        i1=i1+1
        goto 51
      endif
70    continue
      write(iout,6022) 'cles' ,j1,j1+j-1,''''//specia(1:1)//''''
     +                   ,(','''//specia(i:i)//'''',i=2,j)
      write(iout,'(5x,''&   /'')')
      j1=j1+j
      if(j.eq.228) goto 50
6021  format(6x,'data (', a6 , '(i),i=',i4,',',i4,')  /' ,i4,6(a1,i4)
     +      ,  17 (/5x,'&',13(a1,i4)) )
6022  format(6x,'data (', a6 , '(i),i=',i4,',',i4,')  /' ,a3,6(a4)
     +      ,  17 (/5x,'&',13(a4)) )
      end

