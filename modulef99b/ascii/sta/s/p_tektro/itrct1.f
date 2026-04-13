c      tektronix en entree
      subroutine itrct1(instru,t1,t2,t3,it1,it2,it3,string)
c
      save
      include  'key_board.ins'
 
      character*(*)string
      real t1(*),t2(*),t3(*)
      integer it1(*),it2(*),it3(*)
c
      integer itype,nbres,ix1,iy1,count,maxi,instru,ix,iy,izero(2)
      integer iun(2),i
      character*1 ic,mouse
      real v1(2),v2(2),coef,epais,x,y,x1,y1
      real pos(2),zero(2),rr,vv,bb
      character*256 buf
      real pixel,cm,pixelh
c       pixelh = taille de l'ecran en pixels  (hauteur)
      parameter(pixelh=3119.)
c       pixel = taille de l'ecran en pixels  (largeure)
      parameter(pixel=4096.)
c       cm = taille de l'ecran en centimetres  (largeure)
      parameter(cm=35.75)
      data zero/0.,0./,izero/0,0/,iun/1,1/
c
c  toutes les coordonnes rendues par cette subroutine sont
c  en centimetres
c
      goto(1,2,3,4,5,6,7,8,9),instru
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'TEKTRONIX 4014          (entrees possibles)')
c                                                       { definition des
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
        endif
      endif
      print*,'itrct1: codop inconnu',instru
      return
1     continue
c     init du perif d'entree
c     it1= numero du peripherique
      print*,'initialisation de itrct1 tektronix'
      call perif1(1,zero,zero,zero,iun,izero,izero,it2,' ')
      coef=cm/pixel
c     valeurs des touches pour tektronix
      bs=char(8)
      cr=char(13)
      del=char(127)
      mark=char(0)
      line_del=char(0)
      char_del=char(0)
      marg_left=char(0)
      cmd=char(0)
      marg_right=char(0)
      pad_left=char(0)
      curs_down=char(0)
      pad_right=char(0)
      curs_left=char(0)
      next_window=char(0)
      curs_right=char(0)
      pad_up=char(0)
      curs_up=char(0)
      pad_down=char(0)
      pop=char(0)
      again=char(0)
      exit=char(0)
      back_space=char(8)
      return=char(13)
      shell=char(0)
      copy=char(0)
      tpast=char(0)
      grow=char(0)
      move=char(0)
      hold=char(0)
      cut=char(0)
      undo=char(0)
      help=char(0)
      redraw=char(254)
      resize=char(255)
      return
c
2     continue
c     getxy
c     renvoie  t1(1)=x c.m. , t2(1)=y c.m.
      call gxytk4(t1(1),t2(1),ic,mouse,1)
      return
c
3     continue
c     getxyc
c     renvoie  t1(1)=x c.m. , t2(1)=y c.m. , string = le caractere entre
      call gxytk4(t1(1),t2(1),string(1:1),mouse,1)
      return
c
4     continue
c     stroke (edition d'une ligne brisee)
c     en entree
c        it1(1)= nombre maximum de points a rentrer
c        it1(2)= contrainte
c           it1(2)=0  pas de contraintes
c           it1(2)=1 deux points successifs de la courbe entree sont
c                    separes au min par t3(1) c.m. et au max par t3(2) c
c     en sortie
c     it2(1)= nombre de points effectivement rentres
c        t1 = tableau des x en c.m.
c        t2 = tableau des y en c.m.
c
c     utilisation de stroke
c     pour entrer un point:tapez  i
c     pour finir:taper f
c     pour annuler tous les points entres:tapez r
c     pour annuler le dernier point entre:tapez a
c     pour savoir combien de points sont entres:tapez t
c     pour changer le type des lignes tracees tapez c
c     pour changer l'epaisseur des traits tapez  e
c     remarque:au fur et a mesure que les points sont entres,ils sont jo
c
c
      call zstrok(t1,t2,t3,it1,it2,gxytk4,mouse,1)
      return
 
5     continue
c      print*,'itrct1:getext'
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
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,gxytk4,mouse,3)
      return
 
6     continue
c      print*,'itrct1:getnum'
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
       call zgnum(t1,t2,t3,it1,it2,it3,string,gxytk4,mouse,3)
       return
 
 
7     continue
c     gethit
c      out:
c         it1(1)= numero du segment designe
c         it1(2)= valeur associee aux composantes elementaires designes
c                     ( valeur donnee par debas(*)  sinon -1 )
        print*,'gethit de itrct1 (tektronix) non implemente!'
        it1(1)=-1
        it1(2)=-1
      return
c
8     continue
c     out : taille de la tablette  en c.m. dans t1
      t1(1)=0.
      t1(2)=cm
      t1(3)=0.
      t1(4)=t1(2)*pixelh/pixel
      return
c
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
      it1(1)=1
      it2(1)=0
      return
      end
