      subroutine itrct0(instru,t1,t2,t3,it1,it2,it3,string)
c     peripherique nul ( ne fait rien )
      character*(*)string
      real t1(*),t2(*),t3(*)
      integer it1(*),it2(*),it3(*)
      integer instru
c                           ==========================
      integer ibid
      real bidon
 
      goto(1,2,3,4,5,6,7,8,9),instru
      if(instru.lt.0)then
C      interrogation du device}
        if(    instru.eq.-1)then
C       impression }
          call wchari(it1(1),'peripherique nul ( ne fait rien )')
          return
        elseif(instru.eq.-2)then
C       definition des parametre d'appel avec dialogue}
          return
        elseif(instru.eq.-3)then
C       definition des parametre d'appel sans dialogue }
          return
        endif
      endif
      call wchari(instru,' itrct0 (peripherique nul). codop inconnu')
      return
 
1     continue
c     init du perif d'entree
      return
 
2     continue
c     getxy
c     out:
c      renvoie t1(1)=x (c.m.) , t2(1)=y (c.m.)
c     et renvoie les coordonnees em c.m.
      t1(1)=0.5
      t2(1)=0.5
      return
 
3     continue
c     getxyc
c     out:
c     renvoie  t1(1)=x (c.m.) , t2(1)=y (c.m.)
c              string(1:1) = le caractere entre avec x,y
      t1(1)=0.5
      t2(1)=0.5
      string(1:1)='F'
      return
 
4     continue
c     stroke (edition d'une ligne brisee)
c     in:
c        it1(1)= nombre maximum de points a rentrer
c        it1(2)= contrainte
c           it1(2)=0  pas de contraintes
c           it1(2)=1 deux points successifs de la courbe entree sont
c                    separes au min par t3(1) c.m. et au max par t3(2)
c       c.m.
c     out:
c     it2(1)= nombre de points effectivement rentres
c        t1(1:it2(1)) = tableau des x en c.m.
c        t2(1:it2(1)) = tableau des y en c.m.
      it2(1)=0
      return
 
 
5     continue
c      print*,'itrct1:getext'
c     in:
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       string(1:it1(1)) = texte a imprimer avant d'entrer le texte
c     out:
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       string(it1(1)+1:it1(1)+it3(1))=texte entre
      it3(1)=0
      return
 
6     continue
c      print*,'itrct1:getnum'
c     in:
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
c       it2(2)= contrainte
c                 0=pas de contrainte
c                 1 contraintes min et max sur les nombres
c                    les contraintes se trouvent dans:
c                   it3(1)=min, it3(2)=max pour entiers
c                   t3(1) =min, t3(2) =max pour les reels
c       string(1:it1(1)) = texte a imprimer avant d'entrer le nombre
c
c     out:
c       suivant le type:
c       it3(3)= nombre entier ou booleen (0=true, 1=false)
c        t3(3)= nombre reel
c       si l'utilisateur tape (rc) on ne modifie pas les variables en
c       out
      it3(3)=0
      t3(3)=0.
      return
 
7     continue
c     gethit
c      out:
c         it1(1)= numero du segment designe
c         it1(2)= valeur associee aux composantes elementaires designes
c                     ( valeur donnee par debas(*)  sinon -1 )
        it1(1)=-1
        it1(2)=-1
      return
 
8     continue
c     out : taille de la tablette  en c.m. dans t1(1:4)
 
c      si la tablette a la meme taille que l'ecran
       call perfgn(17,t1,bidon,bidon,0,0,0,ibid,' ')
      return
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
c       indefini
      it1(1)=1
      it2(1)=ichar('F')
      return
      end
