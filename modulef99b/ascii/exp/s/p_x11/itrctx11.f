      subroutine itrctx11(instru,t1,t2,t3,it1,it2,it3,string)
      character*(*)string
      real t1(*),t2(*),t3(*)
      integer it1(*),it2(*),it3(*)
      integer instru
      save  
c=======================================================================
c     defini pour un device particulier la valeur de certaines touches
c         c'est la valeur rendue par getxyc
       include 'key_board.ins'
c=======================================================================
      common/perx11/coef,xmm,ymm,xp,yp,xmin,xmax,ymin,ymax
     +      ,nufont
     +  ,x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
     +  ,verbose
c      coef de transformation des C.M. en pixels }
      real coef
c     taille de l'ecran en mm et en pixe
      integer*4 xmm,ymm,xp,yp
      real xmin,xmax,ymin,ymax
      integer*4 nufont
c     tailles du pad et de la fenetre graphique en pixels
      integer *4 x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
      logical verbose
 
 
      external getx11
      integer*4 button,ix,iy
      integer count
      integer i,i1
      integer l
c     defini les 3 caracteres rendus  par la souris
      character*1 mouse(3)
      character*72 xhlp(9)
      data xhlp/
     +  'bs        ^h ; back_space ^h ; return   ^m ; cr         ^m;'
     + ,'lf        ^j ; line_del   ^k ; char_del ^\\ ;'
     + ,'marg_left ^a ; marg_right ^e ; undo     ^_ ; hold      ^s ;'
     + ,'pad_left  ^q ; pad_right  ^r ; pad_up   ^z ; pad_down  ^v ;'
     + ,'curs_left ^b ; curs_right ^f ; curs_up  ^n ; curs_down ^p ;'
     + ,'pop       ^u ; again      ^i ; exit     ^d ; shell     ^x ;'
     + ,'copy      ^o ; tpast      ^y ; grow     ^g ; cut       ^w ;'
     + ,'help      ^t ; cmd        ^c ; mark     ^~ ; move      ^l ;'
     + ,'next_window ^];'
     + /
      data count/0/
c
c  toutes les coordonnes rendues par cette subroutine sont
c  en centimetres
c
      goto(1,2,3,4,5,6,7,8,9),instru
c     interrogation du device
      if(instru.lt.0)then
c       impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'x WINDOW Version 11.3')
          return
c        definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          mouse(1)=char(251)
          mouse(2)=char(252)
          mouse(3)=char(253)
          it2(1)=ichar(mouse(1))
          it2(2)=ichar(mouse(2))
          it2(3)=ichar(mouse(3))
c         definition des parametre d'appe
          if(instru.eq.-2)then
            l=1
          call rchars(
     +       '  caractere rendu par le  boutons 1 de la souris'         #FR
c    +       '  returned character by the button 1 of the mouse'        #GB
     +       ,mouse(1),l)
            it2(1)=ichar(mouse(1))
          call rchars(
     +       '  caractere rendu par le  boutons 2 de la souris'         #FR
c    +       '  returned character by the button 2 of the mouse'        #GB
     +       ,mouse(2),l)
            it2(2)=ichar(mouse(2))
          call rchars(
     +       '  caractere rendu par le  boutons 3 de la souris'         #FR
c    +       '  returned character by the button 3 of the mouse'        #GB
     +       ,mouse(3),l)
            it2(3)=ichar(mouse(3))
            return
          elseif(instru.eq.-3)then
            return
          endif
        endif
      endif
      call wchari(instru
     +     ,'  itrctx11: CODOP INCONNU')                                #FR
c    +     ,'  itrctx11: UNKNOWN OPERATING CODE')                       #GB
      return
 
1     continue
c     init du perif d'entree
c       in:
c         it1(1),it2(1)
c     it1(1)= numero du peripherique
c     it2(1)= valeur en entier du caractere qui doit etre rendu par le b
c     it2(2)= valeur en entier du caractere qui doit etre rendu par le b
c     it2(3)= valeur en entier du caractere qui doit etre rendu par le b
      mouse(1)=char(it2(1))
      mouse(2)=char(it2(2))
      mouse(3)=char(it2(3))
      print*,'INITIALISATION DE ITRCTX11 '
c     +      ,'"',mouse(1),'" "',mouse(2),'" "',mouse(3),'"'
      if(count.eq.0)then
        count=1
        if(verbose)then
          print*,'X11: Controls correspondants aux touches d''edition:' #FR
c         print*,'X11: Control keys for editing'                        #GB
          print '(8(a,a/))',('     ',xhlp(i),i=1,8)
        endif
      endif
c     valeurs des touches pour appollo
c        controls correspondants
c
c      bs         =char(8)     ^h
c      back_space =char(8)     ^h
c      return     =char(13)    ^m
c      cr         =char(13)    ^m
c      lf         =char(10)    ^j
c      del        =char(127)
c      mark       =char(30)    ^~
c      line_del   =char(11)    ^k
c      char_del   =char(28)    ^\
c      cmd        =char(2)     ^b
c      marg_left  =char(22)    ^v
c      marg_right =char(14)    ^n
c      pad_left   =char(15)    ^q
c      pad_right  =char(5)     ^e
c      pad_up     =char(26)    ^z
c      pad_down   =char(3)     ^c
c      curs_left  =char(1)     ^a
c      curs_right =char(4)     ^d
c      curs_up    =char(23)    ^w
c      curs_down  =char(24)    ^x
c      pop        =char(21)    ^u
c      again      =char(9)     ^i
c      exit       =char(15)    ^o
c      shell      =char(16)    ^p
c      copy       =char(6)     ^f
c      tpast      =char(7)     ^g
c      grow       =char(12)    ^l
c      cut        =char(18)    ^r
c      undo       =char(20)    ^t
c      move       =char(25)    ^y
c      help       =char(31)    ^?
c
      bs=char(8)
      cr=char(13)
      lf=char(10)
      del=char(127)
      mark=char(30)
      line_del=char(11)
      char_del=char(28)
      cmd=char(3)
      marg_left=char(1)
      marg_right=char(5)
      pad_left=char(17)
      pad_right=char(18)
      pad_up=char(26)
      pad_down=char(22)
      curs_left=char(2)
      curs_right=char(6)
      curs_up=char(14)
      curs_down=char(16)
      next_window=char(29)
      pop=char(21)
      again=char(9)
      exit=char(4)
      shell=char(24)
      copy=char(15)
      tpast=char(25)
      grow=char(7)
      hold=char(19)
      cut=char(23)
      undo=char(31)
      move=char(12)
      help=char(20)
      back_space=char(8)
      return=char(13)
      funct1=char(192)
      funct2=char(193)
      funct3=char(194)
      funct4=char(195)
      funct5=char(196)
      funct6=char(197)
      funct7=char(198)
      funct8=char(199)
      funct9=char(187)
      funct10=char(185)
      funct11=char(184)
      funct12=char(183)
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
      sfunct10=char(223)
      sfunct11=char(224)
      sfunct12=char(225)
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
c     getxy
c     out:
c       t1(1),t2(1)
c      renvoie t1(1)=x (c.m.) , t2(1)=y (c.m.)
      call getxycx11(button,ix,iy)
      iy=dy_aff-iy
      t1(1)=ix/coef
      t1(2)=iy/coef
      return
 
3     continue
c     getxyc
c     out:
c       t1(1),t2(1),string(1:1)
c     renvoie  t1(1)=x (c.m.) , t2(1)=y (c.m.)
c              string(1:1) = le caractere entre avec x,y
      call getx11(t1(1),t2(1),string(1:1),mouse,3)
      return
 
4     continue
c     stroke (edition d'une ligne brisee)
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
c     exemple d'implementation de stroke
c        pour savoir combien de points sont entres tapez t
c        pour changer le type des lignes tapez c
c        pour changer l'epaisseur du trait tapez e
c        pour annuler le dernier point entre tapez a
c        pour finir tapez f
c        pour annuler tous les points entres tapez r
c        tout autre chose entrera un point
      call zstrok(t1,t2,t3,it1,it2,getx11,mouse,3)
      return
 
5     continue
c      print*,'itrct1:getext'
c     in:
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
       call zgtext(t1,t2,t3,it1,it2,it3,string,getx11,mouse,3)
      return
 
6     continue
c      print*,'itrct1:getnum'
c     in:
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte a imprimer avant d'entrer le nombre
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
c       it2(2)= contrainte
c                 0=pas de contrainte
c                 1 contraintes min et max sur les nombres
c                    les contraintes se trouvent dans:
c                   it3(1)=min, it3(2)=max pour entiers
c                   t3(1) =min, t3(2) =max pour les reels
c
c     out:
c       suivant le type:
c       it3(3)= nombre entier ou booleen (0=true, 1=false)
c        t3(3)= nombre reel
c       si l'utilisateur tape (rc) on ne modifie pas les variables en ou
       call zgnum(t1,t2,t3,it1,it2,it3,string,getx11,mouse,3)
       return
 
7     continue
c     gethit
c      out:
c         it1(1)= numero du segment designe
c         it1(2)= valeur associee aux composantes elementaires designes
c                     ( valeur donnee par debas(*)  sinon -1 )
        call wchars('GETHIT de itrctx11 (X WINDOW 11) non implemente!')
        it1(1)=-1
        it1(2)=-1
      return
8     continue
 
c     out : taille de la tablette  en c.m. dans t1(1:4)
        t1(1)=xmin
        t1(2)=xmax
        t1(3)=ymin
        t1(4)=ymax
      return
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=3
      do 87657 i=1,it1(1)
        it2(i)=ichar(mouse(i))
87657 CONTINUE
      return
      end
