       subroutine zgnum(t1,t2,t3,it1,it2,it3,string,zgtxyc,mouse,n)
       character*(*) string
       real t1(*),t2(*),t3(*)
       integer it1(*),it2(*),it3(*)
       integer n
c      getnum generique
c      elle permet aux personnes fatiguees d'avoir la fonction
c       facilement
c      cette programation n'est pas geniale
c      les personnes dynamiques pouront faire mieux pour leur terminal
c       particulier
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c      la subroutine zgtxyc doit avoir la forme zgtxyc(x,y,c,mouse,n)
c                      real x,y   ! en c.m.
c                      integer n
c                      character*1 c,mouse(n)
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte a imprimernon editable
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
c      position des caracters
       real posx(255)
       character*1 mouse(n)
       external zgtxyc
       include  'key_board.ins'
 
      character*1 c
      integer save_int,nb,maxnb
      integer save_bool
      parameter (maxnb=255)
      character*255 buf,edibuf
      integer i,j,k,savi
      real ix1,iy1
      real y,save_reel,coefs,pfin(2)
      double precision reel
      real taille,sens
      integer jeux
      integer color
      integer INT,FLOAT,BOOL
      parameter(INT=0,FLOAT=1,BOOL=2)
      integer VRAIS,FAUX
      parameter(VRAIS=0,FAUX=1)
         
      edibuf=string(1:it1(1))  ! texte non editable
      if(it2(1).eq.INT)then
        save_int=it3(3)
        write(edibuf(it1(1)+1:),'(i10)')save_int
        nb=10
      elseif(it2(1).eq.FLOAT)then
        save_reel=t3(3)
        write(edibuf(it1(1)+1:),'(1P,G16.7)')save_reel
        nb=16
      else     ! BOOL
        save_bool=it3(3)
        if(save_bool.eq.0)then
           edibuf(it1(1)+1:)='T'
        else
           edibuf(it1(1)+1:)='F'
        endif
        nb=1
      endif
6666  continue
c     lecture du nombre
      call zgtext( t1,t2,pfin,it1,maxnb,nb,edibuf,zgtxyc,mouse,n)
      buf(1:)=edibuf(it1(1)+1:it1(1)+nb)  ! recopie la partie editable ( le nombre)
         
c     analyse du nombre
      i=nb
666   continue
      if(i.eq.0)then
        if(it2(1).eq.INT)then
          it3(3)=save_int
        elseif(it2(1).eq.FLOAT)then
          t3(3)=save_reel
        else      ! BOOL
          it3(3)=save_bool
        endif
c       on ne touche a rien
        return
      elseif(buf(i:i).eq.' ')then
        i=i-1
        goto 666
      endif
c     boucle pour eventuellement rajouter un point
      k=0
      buf(i+1:)=' '
      do j=1,i
        if(buf(j:j).eq.'.')k=k+1
        if(k.ge.2)buf(j:j)=' '
      enddo
      if(k.eq.0)then
         i=i+1
         buf(i:i)='.'
      endif
      if(it2(1).eq.INT)then
        read(buf,'(g32.12)',err=7777)reel
        if(abs(reel).lt.2**30)then
          it3(3)=nint(reel)
        else
          call wchars(
     +       'GETNUM ENTIER trop grand recommencez!')                   #FR
c    +       'GETNUM INTEGER too big, Retry!')                          #GB
          goto 6666
        endif
        if(it2(2).eq.0)then
c         pas de contraintes
        else
c         contraintes
          if(it3(3).lt.it3(1).or.it3(3).gt.it3(2))then
            write(buf,'(a,i10,a,i10,a,i10,a)')
     +           'GETNUM ENTIER'                                        #FR
c    +           'GETNUM INTEGER'                                       #GB
     +           ,it3(3)
     +           ,' hors des limites, (min='                            #FR
c    +           ,' out off bounds, (min='                              #GB
     +           ,it3(1),' max=',it3(2),')
     +           , recommencez!'                                        #FR
c    +           , retry!'                                              #GB
            call wchars(buf)
            goto 6666
          endif
        endif
      elseif(it2(1).eq.FLOAT)then
        read(buf,'(g32.12)',err=7777)t3(3)
        if(it2(2).eq.0)then
c         pas de contraintes
        else
c         contraintes
          if(t3(3).lt.t3(1).or.t3(3).gt.t3(2))then
            write(buf,'(A,1P,G11.5,A,1P,G11.5,A,1P,G11.5,A)')
     +           'GETNUM REAL',t3(3)
     +           ,' hors des limites, (min='                            #FR
c    +           ,' out off bounds, (min='                              #GB
     +           ,t3(1),' max=',t3(2),')
     +           , recommencez!'                                        #FR
c    +           , retry!'                                              #GB
            call wchars(buf)
            goto 6666
          endif
        endif
      elseif(it2(1).eq.BOOL)then
        if(    buf(1:1).eq.'y'
     +     .or.buf(1:1).eq.'Y'
     +     .or.buf(1:1).eq.'o'
     +     .or.buf(1:1).eq.'O'
     +     .or.buf(1:1).eq.'0'
     +     .or.buf(1:1).eq.'t'
     +     .or.buf(1:1).eq.'T'
     +     .or.buf(1:2).eq.'.t'
     +     .or.buf(1:2).eq.'.T'
     +     .or.buf(1:3).eq.'.t.'
     +     .or.buf(1:3).eq.'.T.'
     +  )then
          it3(3)=VRAIS
        else
          it3(3)=FAUX
        endif
      endif
      return
7777  continue
      call wchars(
     +  'GETNUM:ERREUR DE SYNTAXE DANS LA VALEUR recommencez!')         #FR
c    +  'GETNUM:SYNTAX ERROR IN THE VALUE. Retry!')                     #GB
      goto 6666
      end
