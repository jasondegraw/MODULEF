      subroutine perif0(icodop,v1,v2,v3,i1,i2,i3,ich,string)
c     peripherique nul ( ne fait rien )
      real v1(*),v2(*),v3(*)
      integer ich(*),icodop,i1,i2,i3
      character *(*)string
c                           ==========================
      save
      integer i,k,color,nbcolo
      real r(0:1),v(0:1),b(0:1)
 
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),icodop
      if(icodop.lt.0)then
C     interrogation du device}
        if(    icodop.eq.-1)then
C      impression dans i1= numero d'ordre}
          call wchari(i1,'peripherique nul ( ne fait rien )')
          return
        elseif(icodop.eq.-2)then
C      definition des parametre d'appel avec dialogue}
          return
        elseif(icodop.eq.-3)then
C      parametres par defauts ( sans dialogue) }
          return
        endif
      endif
      call wchari(icodop,'Erreur perif0 (peripherique NUL).'
     +   //' Codop inconnu')
      return
 
1     continue
c     initialisation
      do 100 i=0,1
       r(i)=i
       v(i)=i
       b(i)=i
100   continue
      color=1
      nbcolo=2
      return
 
2     continue
c        in:
c          i1,i2,i3
c     caracteristiques graphiques (si <0 on ne les prends pas en compte)
c     i1=intensitee
c     i2= si stereo ( droite=4  / gauche=2 )
c     i3=numero de la couleur
      return
 
3     continue
c      in:
c       i1,v1(1)
c     type trace des lignes
c     i1=type trace
c     v1(1) = epaisseur du trait en millimetres (si <0 on ne le prend
c       pas en compte)
      return
 
4     continue
c     ligne
c     in:
c        v1(1:2),v2(1:2)
c     v1,v2  extremites de la ligne en c.m.
      return
 
5     continue
c     texte
c     in:
c       i1,v1(1:2),string(1:i1)
c     i1=nombre de caracs
c     v1=position du texte
c     string=text
      return
 
6     continue
c     in:
c       i1
c     debut zone designable
c      i1=nom a donner a la zone
      return
 
7     continue
c     fin  de zone designable
      return
 
8     continue
c      in:
c        v1(1),v2(1),i1
c     caracteristique de trace du texte
c     v1(1)=taille du texte en centimetres
c     v2(1)=sens trace du texte  en fraction de pi/2.
c     i1=jeux: si i1=0 on cherche la police qui a la taille la plus
c                      proche de celle demandee
      return
 
9     continue
c     debut de facette
      return
 
10    continue
c     fin de facette  on  trace une facette de indx sommets
      return
 
11    continue
c     clean de l'ecran
      return
 
12    continue
c     in:
c       ich(1),i1
c     display du segment  de numero ich(1)
c      i1=0 affichage normal, i1=1 mise en evidence du segment
      return
 
13    continue
c     in:
c       ich(1)
c     open du segment de numero ich(1), il est cree eteint.
c        si il existe deja, il complete
      return
 
14    continue
c     close fermeture du segment ouvert
      return
 
15    continue
c     in:
c       ich(1)
c     kill du segment de numero ich(1)
      return
 
16    continue
c     in:
c       ich(1)
c     effacement du segment de numero ich(1)
      return
 
17    continue
c      out:
c        v1(1:4)
c     renvoie la taille de l'ecran dans v1
c     taille de l'ecran en centimetres (xmin,xmax,ymin,ymax)
      v1(1)=0.
      v1(2)=1.
      v1(3)=0.
      v1(4)=1.
      return
 
18    continue
c     teste si le segment de numero ich existe
c     in:
c        ich(1)=numero du segment
c     out:
c        i2= 0 si nom existe
c        i2#0  si nom n'existe pas
       i2=1
      return
 
19    continue
c     renvoie le numero du segment suivant
c     in:
c       i1=1 initialisation de la recherche des noms
c       i1=0 nom suivant
c     out:
c       i2=0 si la cle suivante existe
c       i2=1 s'il n'y a plus de cle
c       ich(1)=numero du segment
      i2=1
      return
 
20    continue
c     update des modifications , on met l'ecran a jour
      return
 
21    continue
C      fin du device }
c     fin  in:
      return
 
22    continue
c     stereo  in :i1=1 (oui) i1=0 (non)
c             out: i2=0 ok on fait la stereo
c                  i2#0 on ne peut pas faire
      i2=1
C      pas de stereo }
      return
 
23    continue
c      inqcol: out:
c               v1(1),v2(1),v3(1)
c              renvoie dans v1(1),v2(1),v3(1) [0...1] le r,v,b courant
       v1(1)=r(color)
       v2(1)=v(color)
       v3(1)=b(color)
       return
 
24    continue
c     setcol:in:
c             v1(1),v2(1),v3(1)
c             force v1(1),v2(1),v3(1) [0...1] comme couleur courante
c         color = couleur courante
      color=1
      if(v1(1).eq.0..and.v2(1).eq.0..and.v3(1).eq.0.)then
        color=0
      endif
      return
 
25    continue
c     inbcol: out:
c               i1 = le nombre de couleurs possibles  (>=2)
       i1=nbcolo
      return
 
 
26    continue
c     settbc: in:
c              v1(1:),v2(1:),v3(1:),i1,i2
c             out:
c              i3
c             force v1(1:),v2(1:),v3(1:) [0..1] dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             renvoie i3=0 si table modifiable sinon i3#0
       i3=1
      return
 
27    continue
c     inqtbc: in:
c               i1,i2
c             out
c               v1(1:),v2(1:),v3(1:)
c             renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
c             la table de couleur courante entre les indices i1 et i2
c       inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       k=1
       do i=max(0,min(i1,i2)),min(nbcolo-1,max(i1,i2))
         v1(k)=r(k-1)
         v2(k)=v(k-1)
         v3(k)=b(k-1)
         k=k+1
       enddo
      return
 
28    continue
c--------  clip hardware sur le rectangle defini par v1(1:4)
c       ------------
c       in:
c         v1(1:4) = xmin,xmax,ymin,ymax en c.m.
c         i1 = 1 => clip
c         i1 = 0 => pas de clip
      return
 
29    continue
c     inqfac: out:
c            i1=0 si effacement selectif
c               ( c.a.d. si prioritee temporelle pour le filling)
c            i1#0 si pas d'effacement selectif
      i1=1
      return
 
30    continue
c     inqcur: out:
c           i1=0 si il existe des entrees associes a ce device
c                  device(n) ==> devici(n)
c           i1#0 si pas d'entrees associees a ce device
      i1=0
      return
 
31    continue
c     inqmqt: out:
c              i1=0 si qualitee max du text est hard_ware
c                        (le text soft est plus mauvais que le hard )
c              i1=1 si qualitee max du text est soft_ware
c                        (le text hard est plus mauvais que le soft )
      i1=1
      return
 
32    continue
c      in:
c        v1(1:2)
c     ctrtxt: centrage des textes .
c               v1(1) => deltax,  v1(2)=deltay
      return
 
33    continue
c      inquire du nombre maxi de segments geres---------- ( s.p. inqsgm)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c      si i1 >0 cela signifie que l'on gere correctement toutes les
c       instructions:
c                                                       ======
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
 
       i1=0
C      aucun }
      return
 
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      return
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 , i2 = choix couleur/nb)
      call wchars('pas de hard-copy pour perif0!')
      return
 
36    continue
c      commentaire
      return
      end
