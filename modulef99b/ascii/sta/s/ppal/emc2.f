c****************************************************************
      program emc2
c****************************************************************
c               explications pour ajouter une application
c   il faut ajouter:
c 1) dans init la definition de la fenetre du menu fmenu(*,appli)
c               ( cf.menu4 )
c 2) dans inimn les textes et les valeurs des cases pour appli.
c          txcase(*,appli)
c           vcase(*,appli)
c     dans cmenu(*,appli) le nombre de lignes et de colonnes
c     du menu de appli.
c     dans flcase(*,appli) les cases actives
c                ( cf. menu4)
c 3) dans menu3 genera, un appel a l'application avec une valeur
c       mettre a jour la boucle qui met a true les menus actifs
c                          (flcase(i,appli))
c 4) creer une subroutine inix (voir ini4)
c 5) dans emc2_commons rajouter mxreglx et aplix = numero
c 6) creer une subroutine lireglx (voir liregl4)
c 7) dans le programme principal pec rajouter un call inix
c 8) dans la fonction genera rajoutere un teste pour l'application
c        if(act.eq.999)then.....
c    rajouter  external et integer nom action de appli
c    rajouter une action qui charge l'application
c      (voir les autres actions de genera pour le chargement d'une appli
c 9) modifier la grammaire de genera pour rajouter un appel a appli
c 10)creer une subroutine d'action pour l'application
c 11)ecrire une grammaire pour l'application
c****************************************************************
c
c----------------------------------------------------
      integer mxbdx,mxlistx
      parameter(mxbdx=10000,mxlistx=50000)
      integer nbpmxx,nbamxx,nbtmxx,nbsdmxx,lworkx
      parameter(nbpmxx=50000,nbamxx=10000,nbtmxx=2*nbpmxx-2,nbsdmxx=2000
     +         ,lworkx=11*nbpmxx+nbtmxx)
c----------------------------------------------------
      include 'ext_flisp_g.ins'
      include 'emc2_commons_g.ins'
       
c
      external scan0,anal0,design,init2
      integer scan0,anal0,design
      logical init2,tmplgq
c
c

      integer i
      logical ouinon
c--------------------- init des common des tailles de common 
      call espion('EMC2')
      mxbd=mxbdx
      mxlist= mxlistx
      nbpmx=nbpmxx
      nbamx=nbamxx
      nbtmx=nbtmxx
      nbsdmx=nbsdmxx
      lwork=lworkx
c------------------
10    continue
C      print*,'Vous avez l''immense chance d''utiliser EMC2.'           #FR
       print*,'You have the big chance to use EMC2'                     #GB
C      print*,'nb. sommet max.',nbpmx,', taille bd',mxbd                #FR
       print*,'nb. vertices max.',nbpmx,', size db',mxbd                #GB
      devic=0
      call defdev(devic,parout,parin,parstr)
      call inqcur(ouinon)
      if(.not.ouinon)then
        print*,'Erreur de device, pas d''entrees possible'
        call enddev(devic)
        goto  10
      endif
      call clip(.true.)
c     init des indices des couleurs
      call inicol
c     init position des menus et des fenetres et de leurs couleurs
c     et init des contenu des menus
      tmplgq  = init2(0) 
      
c     fenetre et masque d'entree du curseur
      call fentri(ecran(1),ecran(2),ecran(3),ecran(4))
      call masqui(ecran(1),ecran(2),ecran(3),ecran(4))
c     valeur initial de l'etat du system
      rayon=1.
      distan=1.
      angle=0.
      raport=1.
      nombre=0
      copies=0
      echel=1.
      numer=0.
      nureff=0
      nbintr=1
      lgintr=1.
      nudsd=1
      raisoo=1.
      cosmnt =  cos(5*pi/180.)
      cosmxt =  cos(175.*pi/180.)
      cosmnq =  cos(5*pi/180.)
      cosmxq =  cos(175.*pi/180.)
      mkelem = .true.
      bgptf =.false.
      nbt=0
      nbs=0
      nba=0
      nbsd=0
      optdrw =0
c     inite pour le flip flop de la designation par touches
      fliflo = .true.
c     numero menu initial
      numenu=1
      vlmenu=coord
      nucase=1
      x=0.
      y=0.
c     gecran
      ptmsq=0
      do 2 i=0,mxmsq
        pmsq(1,i)=masque(1)
        pmsq(2,i)=masque(2)
        pmsq(3,i)=masque(3)
        pmsq(4,i)=masque(4)
2     continue
 
c     pas interpretation sur fichier on fait getxy
      ptintr=0
c     pas de trace
      trace=0
      tracex=' '
 
c     application initiale : constr
      appli=const
c     affichage des menus et des differents cadres
      call afmenu(-1)
c     marquage de la case constuction
c      call menumk(3,12,vmark)
c     affichage de la zone reservee
      call afetat
      call afcalc
 
      call scrtch('init de la bd..............')
      typebd=const
      call razbd
 
c     boite de travail initiale et eps
      call qboite
 
c      call scrtch('on demarre sur l''application construction')
      comp=nil
      sdomn=nil
      link=nil
99    if(anal0(design,scan0).eq.0) then
        call scrtch('underflow:re-envoie de l''analyseur du niveau 0')
      else
        call scrtch('overflow:re-envoie de l''analyseur du niveau 0')
      endif
      goto 99
      end
