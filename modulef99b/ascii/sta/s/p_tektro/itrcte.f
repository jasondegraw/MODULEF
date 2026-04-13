      subroutine itrcte(instru,t1,t2,t3,it1,it2,it3,string)
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c              *** tektronix 4107 ***
c  instru        : numero de la fonction a realiser
c  t1, t2, t3    : tableaux real
c  it1, it2, it3 : valeurs integer
c  string        : tableau integer
c  rmq : toutes les coordonnes rendues par cette subroutine sont
c        en centimetres
c ..............................................................
      save
      include  'key_board.ins'
 
c
      character*(*)string
      real t1(*),t2(*),t3(*)
      integer it1(*),it2(*),it3(*)
c
      common/f3dpere/taille
      integer taille
      integer itype,nbres,ix1,iy1,count,pmax,instru,ix,iy,izero(2)
      integer iun(2),iymax,i,j,k,maxi
      real v1(2),v2(2),coef,epais,x,y,x1,y1
      real pos(2),zero(2),rr,vv,bb
      real xmin,xmax,ymin,ymax
      character*1 ic
      real pixel,cm,pixelh
c       pixelh = taille de l'ecran en pixels  (hauteur)
      parameter(pixelh=3119.)
c       pixel = taille de l'ecran en pixels   (largeure)
      parameter(pixel=4096.)
c       cm = taille de l'ecran en centimetres   (largeure)
      parameter(cm=24.)
      character*255 buf
      data zero/0.,0./,izero/0,0/,iun/14,1/
c
      goto(1,2,3,4,5,6,7,8,9),instru
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'TEKTRONIX 4107')
          return
c                                                       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
        endif
      endif
      print*,'itrcte: instruction inconnu : ',instru
      return
1     continue
c --- initialisation du terminal (s.p. devici)
c     in : it1    = numero du terminal actif
c          ich(*) = informations supplementaires propres au terminal
      print*,'initialisation de itrcte'
c      call perife(1,zero,zero,zero,iun,izero,izero,it2,' ')
      coef = cm/pixel
c     valeurs des touches pour tektronix  ( a verifier pour votre
c       installation...!)
      bs=char(8)
      cr=char(13)
      lf=char(10)
      del=char(127)
      mark=char(129)
      line_del=char(130)
      char_del=char(131)
      marg_left=char(132)
      cmd=char(133)
      marg_right=char(134)
      pad_left=char(135)
      curs_down=char(136)
      pad_right=char(137)
      curs_left=char(138)
      next_window=char(139)
      curs_right=char(140)
      pad_up=char(141)
      curs_up=char(142)
      pad_down=char(143)
      pop=char(144)
      again=char(145)
      exit=char(148)
      back_space=char(149)
      return=char(150)
      funct1=char(192)
      funct2=char(193)
      funct3=char(194)
      funct4=char(195)
      funct5=char(196)
      funct6=char(197)
      funct7=char(198)
      funct8=char(199)
      funct9=char(187)
      funct10=char(0)
      funct11=char(0)
      funct12=char(0)
      shell=char(205)
      copy=char(232)
      tpast=char(233)
      grow=char(234)
      hold=char(235)
      cut=char(236)
      undo=char(237)
      move=char(238)
      help=char(239)
c     en shift
      funct0=char(186)
      sfunct0=char(190)
      sfunct1=char(208)
      sfunct2=char(209)
      sfunct3=char(210)
      sfunct4=char(211)
      sfunct5=char(212)
      sfunct6=char(213)
      sfunct7=char(214)
      sfunct8=char(215)
      sfunct9=char(191)
      sfunct10=char(0)
      sfunct11=char(0)
      sfunct12=char(0)
      smarg_right=char(206)
      spad_left=char(207)
      scurs_down=char(216)
      spad_right=char(217)
      scurs_left=char(218)
      snext_window=char(219)
      scurs_right=char(220)
      spad_up=char(221)
      scurs_up=char(222)
      spad_down=char(219)
      sagain=char(181)
      sread=char(182)
      spop=char(200)
      redraw=char(254)
      resize=char(255)
 
      return
2     continue
c --- entree d'une position (s.p. getxy)
c     out : t1(1) = x en centimetre
c           t2(1) = y en centimetre
      call gxytk4(t1(1),t2(1),ic,mouse,1)
      return
 
3     continue
c --- entree d'une position et saisie d'un caractere (s.p. getxyc)
c     out : t1(1) = x en centimetre
c           t2(1) = y en centimetre
c           string(1:1) = le caractere saisie
      call gxytk4(t1(1),t2(1),string(1:1),mouse,1)
      return
 
4     continue
c --- entree d'une ligne brisee (s.p. stroke)
c     in:
c        it1(1)= nombre maximum de points a rentrer
c        it1(2)= contrainte
c           it1(2)=0  pas de contraintes
c           it1(2)=1 deux points successifs de la courbe entree sont
c                    separes au min par t3(1) c.m. et au max par t3(2) c
c     out:
c     it2(1)= nombre de points effectivement rentres
c        t1(1:it2(1)) = tableau des x en c.m.
c        t2(1:it2(1)) = tableau des y en c.m.
c
c     exemple d'utilisation de stroke
c     pour finir:taper f
c     pour annuler tous les points entres:tapez r
c     pour annuler le dernier point entre:tapez a
c     pour savoir combien de points sont entres:tapez t
c     pour changer le type des lignes tracees tapez c
c     pour changer l'epaisseur des traits tapez  e
c     remarque:au fur et a mesure que les points sont entres,ils sont jo
C
C
      call zstrok(t1,t2,t3,it1,it2,gxytk4,mouse,1)
      return
 
5     continue
c      print*,'itrct5:getext'
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte non editable a imprimer
c       it1(1)=nombre de caracteres du texte non editable a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       it3(1)=nombre de caracteres du texte editable initial
c       string(it1(1)+1:it1(1)+it3(1))=texte editable initial
c     en sortie
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       string(it1(1)+1:it1(1)+it3(1))=texte entre
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,gxytk4,mouse,1)
      return
 
6     continue
c      print*,'itrct5:getnum'
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte a imprimer
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
c       it2(2)= contrainte
c                 0=pas de contrainte
c                 1 contraintes min et max sur les nombres
c                    les contraintes se trouvent dans:
c                   it3(1)=min, it3(2)=max pour entiers
c                   t3(1) =min, t3(2) =max pour les reels
c
c     en sortie
c       suivant le type:
c       it3(3)= nombre entier ou booleen (0=true, 1=false)
c        t3(3)= nombre reel
c       si l'utilisateur tape (rc) on ne modifie pas les variables en
c       out
       call zgnum(t1,t2,t3,it1,it2,it3,string,gxytk4,mouse,1)
       return
 
 
7     continue
c --- entree d'une identification (s.p. gethit)
c     out: it1(1)= numero du segment designe
c          it1(2)= valeur associee aux composantes elementaires designes
c                ( valeur donnee par debas(*)  sinon -1 )
      it1(1)=-1
      it1(2)=-1
      return
 
8     continue
c --- dimension de la surface entree (s.p. szscri)
c     out : t1(1)=xmin ; t1(2)=xmax ; t1(3)=ymin ; t1(4)=ymax
      iymax =  pixelh
      xmin  = 0.
      xmax  = cm
      ymin  = 0.
      ymax  = (iymax-1) *coef
      t1(1) = xmin
      t1(2) = xmax
      t1(3) = ymin
      t1(4) = ymax
      return
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=1
      it2(1)=0
      return
      end
