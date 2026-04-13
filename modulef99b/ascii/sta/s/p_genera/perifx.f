      subroutine perifx(icodop,v1,v2,v3,i1,i2,i3,ich,string)
      real v1(*),v2(*),v3(*)
      integer ich(*),icodop,i1,i2,i3
      character *(*)string
c++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c    subroutine de mise au point d'un nouveau peripherique
c++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      integer i,k,n,impr,color,nbcolo,sizef
      real r(0:255),v(0:255),b(0:255)
      integer stream
      character namfil*256
      logical fac
      integer maxcot
      parameter(maxcot=200)
      real xf(maxcot),yf(maxcot)
      integer indx
      external iinfo,zfndtc,longg
      integer iinfo,zfndtc,longg
      save

c      call wchari(icodop,' perifx:ce device n''existe pas en sortie')
c      call tilt

c      if(icodop.gt.1 .and. stream.eq.0) return ! on n'a pas trouve d'etiquette
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),icodop
      impr=iinfo('I')
      if(icodop.lt.0)then
c       interrogation du device}
        if(    icodop.eq.-1)then
c         impression dans i1= numero d'ordre}
          call wchari(i1,'  peripherique OUTPUT NUL (ne fait rien)')
          return
        elseif(icodop.eq.-2)then
          call wchari(icodop
     +          ,'  parametres OUTPUT d''appel avec dialogue')
          ich(1)=1
          string(1:1)=' '
          return
        elseif(icodop.eq.-3)then
          call wchari(icodop
     +          ,'  parametres OUTPUT par defauts sans dialogue')
          ich(1)=1
          string(1:1)=' '
          return
        endif
      endif
      call wchari(icodop
     +       ,'ERREUR PERIFX (peripherique nul). codop inconnu')
      return
 
1     continue
      write(impr,*)' DEVICE',i1
      namfil='PERIFX'
      call getunf(stream,namfil,'.XXX')
      nbcolo=256
      call zcolor(r,v,b,nbcolo)
      color=zfndtc(1.,1.,1.,r,v,b,nbcolo)
      fac=.false.
      impr=iinfo('I')
      if(stream.eq.0) return
      sizef=longg(namfil)
      print*,'Generation sur fichier "',namfil(1:sizef)
     +      ,'"    etiq=',stream
      return
 
2     continue
c        in:
c          i1,i2,i3
c     caracteristiques graphiques (si <0 on ne les prends pas en compte)
c     i1=intensitee
c     i2= si stereo ( droite=4  / gauche=2 )
c     i3=numero de la couleur
      color=i3
      if(stream.eq.0)write(impr,*)' LIGH3',i1,i2,i3
      return
 
3     continue
c      in:
c       i1,v1(1)
c     type trace des lignes
c     i1=type trace
c     v1(1) = epaisseur du trait en millimetres (si <0 on ne le prend
c       pas en compte)
      if(stream.eq.0)write(impr,*)' DRAW3',i1
      if(stream.eq.0)write(impr,*)' THICK',v1(1)
      return
 
4     continue
c     ligne
c     in:
c        v1(1:2),v2(1:2)
c     v1,v2  extremites de la ligne en c.m.
      if(fac)then ! on est dans une face
        indx=indx+1
        if(indx.le.maxcot) then
          if(indx.eq.1)then
            xf(indx)=v1(1)
            yf(indx)=v1(2)
            indx = indx + 1
          endif
          xf(indx)=v2(1)
          yf(indx)=v2(2)
        endif
      else
        if(stream.eq.0) 
     +       write(impr,*)' LINSRN',(v1(k),k=1,2),(v2(k),k=1,2)
      endif
      return
 
5     continue
c     texte
c     in:
c       i1,v1(1:2),string(1:i1)
c     i1=nombre de caracs
c     v1=position du texte
c     string=text
      if(stream.eq.0) 
     +    write(impr,*)' TXTSRN "',string(1:i1),'"',i1,(v1(k),k=1,2)
      return
 
6     continue
c     in:
c       i1
c     debut zone designable
c      i1=nom a donner a la zone
      if(stream.eq.0)write(impr,*)' DEBAS',i1
      return
 
7     continue
c     fin  de zone designable
      if(stream.eq.0)write(impr,*)' finas'
      return
 
8     continue
c      in:
c        v1(1),v2(1),i1
c     caracteristique de trace du texte
c     v1(1)=taille du texte en centimetres
c     v2(1)=sens trace du texte  en fraction de pi/2.
c     i1=jeux: si i1=0 on cherche la police qui a la taille la plus
c                      proche de celle demandee
      if(stream.eq.0)write(impr,*)' DRW3TX',v1(1),v2(1),i1
      return
 
9     continue
c     debut de facette
      fac=.true.
      indx=0
      if(stream.eq.0) write(impr,*)' DEBFAC',i1
      return
 
10    continue
c     fin de facette  on  trace une facette de indx sommets
      if(stream.eq.0) write(impr,*)' FINFAC'
      if(fac.and.indx.gt.0)then
        if(indx.gt.maxcot) then
          print *,'####f3d perifx: attention la facette a plus'
     +           ,' de ',maxcot,' cotes. on la tronque'
        endif
        n = min(maxcot,indx-1)
        write (stream,*) 'Face',n,(xf(i),yf(i),i=1,n)
      endif
      return
 
11    continue
c     clean de l'ecran
      if(stream.eq.0) write(impr,*)' CLEAN'
      return
 
12    continue
c     in:
c       ich(1),i1
c     display du segment  de numero ich(1)
c      i1=0 affichage normal, i1=1 mise en evidence du segment
      if(stream.eq.0) write(impr,*)' DSPLAY',ich(1),i1
      return
 
13    continue
c     in:
c       ich(1)
c     open du segment de numero ich(1), il est cree eteint.
c        si il existe deja, il complete
      if(stream.eq.0) write(impr,*)' OPENG',ich(1)
      return
 
14    continue
c     close fermeture du segment ouvert
      if(stream.eq.0) write(impr,*)' CLOSEG'
      return
 
15    continue
c     in:
c       ich(1)
c     kill du segment de numero ich(1)
      if(stream.eq.0) write(impr,*)' KILLG',ich(1)
      return
 
16    continue
c     in:
c       ich(1)
c     effacement du segment de numero ich(1)
      if(stream.eq.0) write(impr,*)' REMOVG',ich(1)
      return
 
17    continue
c      out:
c        v1(1:4)
c     renvoie la taille de l'ecran dans v1
c     taille de l'ecran en centimetres (xmin,xmax,ymin,ymax)
      v1(1)=0.
      v1(2)=30.
      v1(3)=0.
      v1(4)=26.
      if(stream.eq.0) write(impr,*)' SZSCRN',(v1(k),k=1,4)
      return
 
18    continue
c     teste si le segment de numero ich existe
c     in:
c        ich(1)=numero du segment
c     out:
c        i2= 0 si nom existe
c        i2#0  si nom n'existe pas
       i2=1
      if(stream.eq.0) write(impr,*)' INQEXS',ich(1),i2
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
      i2=0
      if(stream.eq.0) write(impr,*)' INQNXS',i1,i2
      return
 
20    continue
c     update des modifications , on met l'ecran a jour
      if(stream.eq.0) write(impr,*)' UPDATE'
      return
 
21    continue
c      fin du device 
c     fin  in:
      if(stream.eq.0) write(impr,*)' ENDDEV',i1
      if(stream .ne.0 )then
        close (stream)
      endif
      return
 
22    continue
c     stereo  in :i1=1 (oui) i1=0 (non)
c             out: i2=0 ok on fait la stereo
c                  i2#0 on ne peut pas faire
      i2=1
c      pas de stereo 
      if(stream.eq.0) write(impr,*)' STEREO',i1,i2
      return
 
23    continue
c      inqcol: out:
c               v1(1),v2(1),v3(1)
c              renvoie dans v1(1),v2(1),v3(1) [0...1] le r,v,b courant
       v1(1)=r(color)
       v2(1)=v(color)
       v3(1)=b(color)
       if(stream.eq.0) write(impr,*)' INQCOL',v1(1),v2(1),v3(1)
       return
 
24    continue
c     setcol:in:
c             v1(1),v2(1),v3(1)
c             force v1(1),v2(1),v3(1) [0...1] comme couleur courante
c         color = couleur courante
      color=zfndtc(v1(1),v2(1),v3(1),r,v,b,nbcolo)
      if(stream.eq.0) write(impr,*)' SETCOL',v1(1),v2(1),v3(1)
      return
 
25    continue
c     inbcol: out:
c               i1 = le nombre de couleurs possibles  (>=2)
      i1=nbcolo
      if(stream.eq.0) write(impr,*)' INBCOL',i1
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
      i3=0
      if(stream.eq.0) write(impr,*)' SETTBC',i1,i2,i3
      k=1
      do i=min(i1,i2),max(i1,i2)
        r(i)=v1(k)
        v(i)=v1(k)
        b(i)=v1(k)
        k=k+1
      enddo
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
      if(stream.eq.0) write(impr,*)' INQTBC',i1,i2
      k=1
      do i=min(i1,i2),max(i1,i2)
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
      if(stream.eq.0) write(impr,*)' CLIPHD',(v1(k),k=1,4),i1
      return
 
29    continue
c     inqfac: out:
c            i1=0 si effacement selectif
c               ( c.a.d. si prioritee temporelle pour le filling)
c            i1#0 si pas d'effacement selectif
      i1=0
      if(stream.eq.0) write(impr,*)' INQFAC',i1
      return
 
30    continue
c     inqcur: out:
c           i1=0 si il existe des entrees associes a ce device
c                  device(n) ==> devici(n)
c           i1#0 si pas d'entrees associees a ce device
      i1=1
      if(stream.eq.0) write(impr,*)' INQCUR',i1
      return
 
31    continue
c     inqmqt: out:
c              i1=0 si qualite max du text est hard_ware
c                        (le text soft est plus mauvais que le hard )
c              i1=1 si qualitee max du text est soft_ware
c                        (le text hard est plus mauvais que le soft )
      i1=0
      if(stream.eq.0) write(impr,*)' INQMQT',i1
      return
 
32    continue
c      in:
c        v1(1:2)
c     ctrtxt: centrage des textes .
c               v1(1) => deltax,  v1(2)=deltay
      if(stream.eq.0) write(impr,*)' CTRTXT',(v1(k),k=1,2)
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
c                   15   killg
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
 
       i1=0
c      aucun
      if(stream.eq.0) write(impr,*)' INQSGM',i1
      return
 
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      if(stream.eq.0) write(impr,*)' INQNCO',color
      return
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 , i2 = choix couleur/nb)
      call wchars('pas de hard-copy pour perif0!')
      if(stream.eq.0) write(impr,*)' HARDCP',i1,i2
      return
 
36    continue
c      commentaire
      if(stream.eq.0) write(impr,*)' COMMEN "',string(1:i1),'"  ',i1
      return
      end
 
