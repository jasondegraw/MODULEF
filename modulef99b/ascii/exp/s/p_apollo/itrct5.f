c     apollo automatique
      subroutine itrct5(instru,t1,t2,t3,it1,it2,it3,string)
      save
      character*(*)string
      real t1(*),t2(*),t3(*)
      integer it1(*),it2(*),it3(*),instru
      include '/sys/ins/base.ins.ftn'
c      include '/sys/ins/smdu.ins.ftn'
      include '/sys/ins/error.ins.ftn'
      include '/sys/ins/gpr.ins.ftn'
      common/coef_apollo/coef,taille_cm,size_scrn,mode,pad_g
      real coef,taille_cm,size_scrn(2)
      integer*2 mode,pad_g
      common /bensapollo_ecran/ size
      integer*2 size(2)
      include  'key_board.ins'
      character*1 c
      character*1 mouse(3)   ! defini les 3 caracteres rendus  
C                           !  par les 3 boutons de la souris
      integer i,ibid,l,i1
      real coefs,bidon
      external curs_dir
c
c
c    cccccccccccc include des parameters definissants les textes cccccc
      character*12 blancs
      character*60 txt1
      character*80 txt2
      character*80 txt3
      character*80 txt4
      character*80 txt5
      character*80 txt6
      character*80 txt7
      character*80 txt8
      character*80 txt9
 
      parameter (blancs='           ')
      parameter (txt1='APOLLO          (entrees possibles)')
      parameter (txt2=blancs//'0  :curseur normal')
      parameter (txt3=blancs//'1  :croix fine centree')
      parameter (txt4=blancs//'2  :croix epaisse centree')
      parameter (txt5='Choisissez le curseur')
      parameter (txt6='  caractere rendu par le  bouton 1 de la souris')
      parameter (txt7='  caractere rendu par le  bouton 2 de la souris')
      parameter (txt8='  caractere rendu par le  bouton 3 de la souris')
      parameter (txt9='itrct5: codop inconnu')
c    ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c
c  toutes les coordonnes rendues par cette subroutine sont
c  en centimetres
c
      goto(1,2,3,4,5,6,7,8,9),instru
      if(instru.lt.0)then !interrogation du device
        if(    instru.eq.-1)then ! impression dans i1= numero d'ordre
          call wchari(i1,txt1)
          return
        elseif(instru.eq.-2.or.instru.eq.-3)then ! definition des
C                                                !parametre d'appel
          mouse(1)=char(251)
          mouse(2)=char(252)
          mouse(3)=char(253)
          it2(1)=2   ! type du curseur 
          it2(2)=ichar(mouse(1))
          it2(3)=ichar(mouse(2))
          it2(4)=ichar(mouse(3))
          if(instru.eq.-2)then  ! definition des parametre d'appel 
c                                 avec dialogue 
            call wchars(txt2)
            call wchars(txt3)
            call wchars(txt4)
            call rintg(txt5,it2(1),0,2)
            l=1
            call rchars(txt6,mouse(1),l)
            it2(2)=ichar(mouse(1))
            l=1
            call rchars(txt7,mouse(2),l)
            it2(3)=ichar(mouse(2))
            l=1
            call rchars(txt8,mouse(3),l)
            it2(4)=ichar(mouse(3))
            return
          elseif(instru.eq.-3)then
            return
          endif
        endif
      endif
      print*,txt9,instru
      return
 
 
1     continue
c     init du perif d'entree
c     it1= numero du peripherique
c     it2(1)= type du curseur
c     it2(2)= valeur en entier du caractere qui doit etre rendu
c             par le bouton 1 de la souris
c     it2(3)= valeur en entier du caractere qui doit etre rendu
c              par le bouton 2 de la souris
c     it2(4)= valeur en entier du caractere qui doit etre rendu
c              par le bouton 3 de la souris
      print*,'initialisation de itrct5 apollo mode direct'
      coefs=1./coef
c     type curseur =it2(1)
c      (0=normal, 1=croix fine centree, 2=croix epaisse centree)
      call set_curseur(min(max(it2(1),0),2))
      mouse(1)=char(it2(2))
      mouse(2)=char(it2(3))
      mouse(3)=char(it2(4))
 
c     valeurs des touches pour appollo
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
      bell=char(7)
      redraw=char(254)
      resize=char(255)
      return
 
2     continue
c     getxy :renvoie  t1(1)=x,t2(1)=y
      call curs_dir(t1(1),t2(1),c,mouse,3)
      return
 
3     continue
c     getxyc:renvoie  t1(1)=x,t2(1)=y, string(1:1)=ic
      call curs_dir(t1(1),t2(1),string(1:1),mouse,3)
      return
 
4     continue
c     stroke (edition d'une ligne brisee)
c     en entree
c        it1(1)= nombre maximum de points a rentrer
c        it1(2)= contrainte
c           it1(2)=0  pas de contraintes
c           it1(2)=1 deux points successifs de la courbe entree sont
c                    separes au min par t3(1) c.m. et au max par
c                    t3(2) c.m.
c     en sortie
c     it2(1)= nombre de points effectivement rentres
c        t1 = tableau des x en c.m.
c        t2 = tableau des y en c.m.
 
      call zstrok(t1,t2,t3,it1,it2,curs_dir,mouse,3)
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
c
       call zgtext(t1,t2,t3,it1,it2,it3,string,curs_dir,mouse,3)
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
c       si l'utilisateur tape (rc) on ne modifie pas les variables
c       en out
 
       call zgnum(t1,t2,t3,it1,it2,it3,string,curs_dir,mouse,3)
       return
 
7     continue
c     gethit
c      out:
c         it1(1)= numero du segment designe
c         it1(2)= valeur associee aux composantes elementaires designes
c                     ( valeur donnee par debas(*)  sinon -1 )
        print*,'gethit de itrct5 (apollo) non implemente!'
        it1(1)=-1
        it1(2)=-1
      return
 
8     continue
c     taille de la tablette en c.m. dans t1
      call perfgn(17,t1,bidon,bidon,0,0,0,ibid,' ')
      return
 
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
c             indefini
      it1(1)=3
      do i=1,it1(1)
        it2(i)=ichar(mouse(i))
      enddo
      return
      end
