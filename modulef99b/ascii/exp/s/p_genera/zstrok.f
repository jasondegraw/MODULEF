       subroutine zstrok(t1,t2,t3,it1,it2,zgtxyc,mouse,n)
       integer it1(*),it2(*)
       real t1(*),t2(*),t3(*)
       integer n
       character*1 mouse(n)
       external zgtxyc
c      stroke generique
c      elle permet aux personnes fatiguees d'avoir la fonction
c       facilement
c      cette programation n'est pas geniale
c      les personnes dynamiques pouront faire mieux pour leur terminal
c       particulier
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c      la subroutine zgtxyc doit avoir la forme zgtxyc(x,y,c,mouse,n)
c                      real x,y  en C.M.
c                      integer n
c                      character*1 mouse(n)
c     en entree
c        it1(1)= nombre maximum de points a rentrer
c        it1(2)= contrainte
c           it1(2)=0  pas de contraintes
c           it1(2)=1 deux points successifs de la courbe entree sont
c                    separes au min par t3(1) c.m. et au max par t3(2)
c       c.m.
c     en sortie
c     it2(1)= nombre de points effectivement rentres
c        t1 = tableau des x en c.m.
c        t2 = tableau des y en c.m.
       include  'key_board.ins'
 
c
c     utilisation de zstrok
c     pour finir:taper f
c     pour annuler tous les points entres:tapez r
c     pour annuler le dernier point entre:tapez a
c     pour savoir combien de points sont entres:tapez t
c     pour changer le type des lignes tracees tapez c
c     pour changer l'epaisseur des traits tapez  e
c     remarque:au fur et a mesure que les points sont entres,ils sont
c       joints
c
      real epais,x1,y1
      integer i,maxi,itype,nbres,count,color
      character*1 c
      character*255 buf
      data count/0/
 
 
      epais=0.2
      maxi=it1(1)
      if(count.eq.0)then
        call wchars(
     +    'pour savoir combien de points sont entres tapez t')          #FR
c    +    'to know how many points entered, enter t')                   #GB
        call wchars(
     +    'pour changer le type des lignes tapez c')                    #FR
c    +    'to change the line type, enter c')                           #GB
        call wchars(
     +    'pour changer l''epaisseur du trait tapez e')                 #FR
c    +    'to change the line thickness, enter e')                      #GB
        call wchars(
     +    'pour annuler le dernier point entre tapez a')                #FR
c    +    'to destroy the last entered point, enter a')                 #GB
        call wchars(
     +    'pour finir tapez f')                                         #FR
c    +    'to end,  enter f')                                           #GB
        call wchars(
     +    'pour annuler tous les points entres tapez r')                #FR
c    +    'to destroy all entered points, enter r')                     #GB
        call wchars(
     +    'tout autre chose entrera un point')                          #FR
c    +    'every other things will create a new point')                 #GB
      endif
      count=1
      call wchari(maxi,
     +         ' est le nombre maximum de points a entrer')             #FR
c    +         ' is the maximum number of points to enter')             #GB
      if(it1(2).ne.0)then
        call wchars
     +       ('contrainte: deux points successifs de la courbe entree') #FR
c    +       ('constraint: two successives points ')                    #GB
        write(buf,'(A,1P,G11.5,A,1P,G11.5,A)')
     +      ' doivent etre separes au min par'                          #FR
c    +      ' should be separate by at least'                           #GB
     +     ,t3(1)
     $     ,' c.m. et au max par'                                       #FR
c    $     ,' c.m. and at most by'                                      #GB
     +     ,t3(2),' c.m.'
        call wchars(buf)
      endif
      itype=0
      nbres=0
      it2(1)=0
      call inqnco(color)
1001  continue
      call zgtxyc(x1,y1,c,mouse,n)
      if(c.eq.'a'.or.c.eq.'A')then
        call wchars(
     +       'on annule le dernier point')                              #FR
c    +       'we destroy the last entered point')                       #GB
        if(nbres.eq.0)goto 1001
        call ligh3(-1,-1,0)
        if(nbres.ge.2)then
          call linsrn(t1(nbres-1),t2(nbres-1),t1(nbres),t2(nbres))
        else
          call txtsrn('+',1,t1(nbres),t2(nbres))
        endif
        call ligh3(-1,-1,color)
        nbres=max(nbres-1,0)
        goto 1001
      elseif(c.eq.'r'.or.c.eq.'R')then
        call wchars(
     +         'on recommence tout')                                    #FR
c    +         'we restart all')                                        #GB
        call ligh3(-1,-1,0)
        do i=1,nbres
          if(i.ge.2)then
            call linsrn(t1(i-1),t2(i-1),t1(i),t2(i))
          else
            call txtsrn('+',1,t1(i),t2(i))
          endif
        enddo
        call ligh3(-1,-1,color)
        nbres=0
        goto 1001
      elseif(c.eq.'f'.or.c.eq.'F')then
        it2(1)=nbres
        return
      elseif(c.eq.'t'.or.c.eq.'T')then
        call wchari(nbres,
     +          ' est le nombre de points entres')                      #FR
c    +          ' is the number of entered points')                     #GB
        goto 1001
      elseif(c.eq.'c'.or.c.eq.'C')then
c       changement de type de trace
        call rintg(
     +       'entrez le nouveau type de trace'                          #FR
c    +       'enter the new drawing type'                               #GB
     +       ,itype,0,3)
        call draw3(itype)
        goto 1001
      elseif(c.eq.'e'.or.c.eq.'E')then
        call rreal(
     +        'entrez la nouvelle epaisseur en  mm.'                    #FR
c    +        'enter the new thickness in mm.'                          #GB
     +        ,epais,0.,1.)
        call thick(epais)
        goto 1001
      else
c       entree d'un point
        if(it1(2).ne.0)then
c         contraintes
          if(nbres.ge.1)then
            if(    sqrt((t1(nbres)-x1)**2+(t2(nbres)-y1)**2) .lt. t3(1)
     $         .or.sqrt((t1(nbres)-x1)**2+(t2(nbres)-y1)**2) .gt. t3(2)
     $        )then
c             rejet
              goto 1001
            endif
          endif
        endif
        nbres=nbres+1
        t1(nbres)=x1
        t2(nbres)=y1
        if(nbres.ge.2)then
          call linsrn(t1(nbres-1),t2(nbres-1),t1(nbres),t2(nbres))
        else
          call txtsrn('+',1,t1(nbres),t2(nbres))
        endif
        if(nbres.ge.maxi)then
          it2(1)=nbres
          return
        endif
        goto 1001
      endif
      end
