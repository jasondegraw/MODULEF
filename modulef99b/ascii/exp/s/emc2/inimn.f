      subroutine inimn
c
c     initialisation du contenu des menus
c
c
      include 'emc2_commons.ins'
c
      integer numn,i,j
 
c     raz des menus
      do 998 j=1,mxmenu
        acmenu(j)=.false.
        do 999 i=1,tmxm
          flcase(i,j)=.false.
          mkcase(i,j)=unmark
999     continue
998   continue
 
c-----------------------------------------------------------------------
c----------- attention designation doit connaitre le numero des cases de
c-----------------------------------------------------------------------
c
c                 ---------  menu 1 (types a designer)(en bas) --------
c                                (pour construction et maillage)
      numn=1
c     nom de ce menu
      txmenu(numn)='DESIGN_CONSTR'
 
      i=1
      txcase(i, numn)='POINT/p'
      vcase (i, numn)=p
      i=i+1
       txcase(i, numn)='DROITE/d'                                       #FR
C      txcase(i, numn)='STRT LINE/l'                                    #GB
      vcase (i, numn)=d
      i=i+1
       txcase(i, numn)='CERCLE/c'                                       #FR
C      txcase(i, numn)='CIRCLE/c'                                       #GB
      vcase (i, numn)=c
      i=i+1
      txcase(i, numn)='ARC/a'
      vcase (i, numn)=a
      i=i+1
      txcase(i, numn)='SEGMT/s'
      vcase (i, numn)=s
      i=i+1
      txcase(i, numn)='SPLINE/~'
      vcase (i, numn)=spl
      i=i+1
       txcase(i,numn)='P MOUSE/m'                                       #FR
C      txcase(i,numn)='MOUSE P/m'                                       #GB
      vcase (i, numn)=ptabl
      i=i+1
       txcase(i,numn)='PT XY/x'                                         #FR
C      txcase(i,numn)='XY PT/x'                                         #GB
      vcase (i, numn)=ptxy
      i=i+1
       txcase(i,numn)='Fi_XY/<'                                         #FR
C      txcase(i,numn)='XY FILE/<'                                       #GB
      vcase (i, numn)=filexy
      i=i+1
       txcase(i,numn)='QLCONQ/q'                                        #FR
C      txcase(i,numn)='ANY/q'                                           #GB
      vcase (i, numn)=qlconq
      i=i+1
       txcase(i,numn)='+ PROCHE\\p'                                     #FR
C      txcase(i,numn)='NEAREST ^n'                                      #GB
      vcase (i, numn)=plupro
      i=i+1
       txcase(i,numn)='EXTREM\\e'                                       #FR
C      txcase(i,numn)='EXTREM ^e'                                       #GB
      vcase (i, numn)=extrem
      i=i+1
       txcase(i,numn)='CENTRE\\c'                                       #FR
C      txcase(i,numn)='CENTER\\c'                                       #GB
      vcase (i, numn)=centre
      i=i+1
       txcase(i,numn)='MILIEU\\m'                                       #FR
C      txcase(i,numn)='MIDDLE ^m'                                       #GB
      vcase (i, numn)=milieu
      i=i+1
       txcase(i,numn)='INTERS/i'                                        #FR
C      txcase(i,numn)='INTERS/i'                                        #GB
      vcase( i,numn)=355
 
c       ... ne pas affecter 306 car  '='  est defini dans calcule
      do 1 j=1,i
        flcase (j,numn)=.true.
1     continue
c     nombre de lignes
      cmenu(1,numn)=1
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
c               ---------  menu 2 (gestion ecran)( a droite) --------
      numn=2
c     nom de ce menu
      txmenu(numn)='GESTION_ECRAN'
 
      i=1
      txcase(i, numn)='ZOOM +'
      vcase (i, numn)=401
      i=i+1
      txcase(i, numn)='ZOOM -'
      vcase (i, numn)=402
      i=i+1
      txcase(i, numn)='TRANSLATION'
      vcase (i, numn)=403
      i=i+1
       txcase(i, numn)='ECHELLE'                                        #FR
C      txcase(i, numn)='SCALE'                                          #GB
      vcase (i, numn)=404
      i=i+1
       txcase(i, numn)='RAFRAICHIR'                                     #FR
C      txcase(i, numn)='REFRESH'                                        #GB
      vcase (i, numn)=405
      i=i+1
       txcase(i, numn)='C_MASQUE'                                       #FR
C      txcase(i, numn)='C_MASK'                                         #GB
      vcase (i, numn)=406
      i=i+1
       txcase(i, numn)='PRECEDENTE'                                     #FR
C      txcase(i, numn)='PREVIOUS'                                       #GB
      vcase (i, numn)=407
      i=i+1
       txcase(i, numn)='SUIVANTE'                                       #FR
C      txcase(i, numn)='NEXT'                                           #GB
      vcase (i, numn)=408
      i=i+1
       txcase(i, numn)='VOIR_TOUT'                                      #FR
C      txcase(i, numn)='SHOW_ALL'                                       #GB
      vcase (i, numn)=409
 
      do 2 j=1,i
        flcase (j,numn)=.true.
2     continue
c     nombre de lignes
      cmenu(1,numn)=i
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
c     nombre de colonnes
 
 
c             ---------  menu 3 (generalitees) (a gauche) --------
      numn=3
c     nom de ce menu
      txmenu(numn)='GENERAUX'
 
      i = 1
       txcase(i, numn)='FINIR ^z'                                       #FR
C      txcase(i, numn)='QUIT ^z'                                        #GB
      vcase (i, numn)=501
      i=i+1
       txcase(i, numn)='INTERROGER'                                     #FR
C      txcase(i, numn)='QUERY'                                          #GB
      vcase (i, numn)=502
      i=i+1
       txcase(i, numn)='DETRUIRE'                                       #FR
C      txcase(i, numn)='DESTRUCT'                                       #GB
      vcase (i, numn)=503
      i=i+1
       txcase(i, numn)='SAUVER'                                         #FR
C      txcase(i, numn)='SAVE'                                           #GB
      vcase (i, numn)=504
      i=i+1
       txcase(i, numn)='RESTAURER'                                      #FR
C      txcase(i, numn)='RESTORE'                                        #GB
      vcase (i, numn)=505
      i=i+1
       txcase(i, numn)='RAZ_BD'                                         #FR
C      txcase(i, numn)='RESET_DB'                                       #GB
      vcase (i, numn)=506
      i=i+1
      txcase(i, numn)='HARD_COPY'
      vcase (i, numn)=507
      i=i+1
      txcase(i, numn)='SOFT_COPY'
      vcase (i, numn)=508
      i=i+1
      txcase(i, numn)='SHELL'
      vcase (i, numn)=509
      i=i+1
       txcase(i, numn)='TRACE'                                          #FR
C      txcase(i, numn)='LOG FILE'                                       #GB
      vcase (i, numn)=510
      i=i+1
       txcase(i, numn)='INTERPRETE'                                     #FR
C      txcase(i, numn)='INTERPRET'                                      #GB
      vcase (i, numn)=512
      i=i+1
      txcase(i,numn)='CONSTRUCTION'
      vcase (i,numn)=const
      i=i+1
      txcase(i,numn)='PREP_MESH'
      vcase (i,numn)=apli2
      i=i+1
      txcase(i,numn)='EDIT_MESH'
      vcase (i,numn)=apli3
 
      do 3 j=1,i
        flcase (j,numn)=.true.
3     continue
c     nombre de lignes
      cmenu(1,numn)=i
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
c             ---------  menu 4 (creation) (en haut) --------
      numn=4
c     nom de ce menu
      txmenu(numn)='CONSTRUCTION'
 
      i = 1
      txcase(i,numn)='POINT'
      vcase (i,numn)=601
      i=i+1
       txcase(i,numn)='CERCLE'                                          #FR
C      txcase(i,numn)='CIRCLE'                                          #GB
      vcase (i,numn)=603
      i=i+1
      txcase(i,numn)='ARC'
      vcase (i,numn)=604
      i=i+1
       txcase(i,numn)='ARRONDI'                                         #FR
C      txcase(i,numn)='ROUND'                                           #GB
      vcase (i,numn)=610
      i=i+1
       txcase(i,numn)='CENTRE'                                          #FR
C      txcase(i,numn)='CENTER'                                          #GB
      vcase (i,numn)=607
      i=i+1
      txcase(i,numn)='DISTANCE'
      vcase (i,numn)=608
      i=i+1
       txcase(i,numn)='RETOURNER'                                       #FR
C      txcase(i,numn)='SWAP'                                            #GB
      vcase (i,numn)=618
      i=i+1
      txcase(i,numn)='COMPLE_ARC'
      vcase (i,numn)=619
      i=i+1
       txcase(i,numn)='COUPER'                                          #FR
C      txcase(i,numn)='CUT'                                             #GB
      vcase (i,numn)=621
      i=i+1
       txcase(i,numn)='AJOUTER'                                         #FR
C      txcase(i,numn)='ADD'                                             #GB
      vcase (i,numn)=625
      i=i+1
       txcase(i,numn)='RAPPORT'                                         #FR
C      txcase(i,numn)='RATIO'                                           #GB
      vcase (i,numn)=617
      i=i+1
      txcase(i,numn)='ROTATION'
      vcase (i,numn)=611
      i=i+1
       txcase(i,numn)='SYMETRIE'                                        #FR
C      txcase(i,numn)='SYMMETRY'                                        #GB
      vcase (i,numn)=613
      i=i+1
       txcase(i,numn)='DROITE'                                          #FR
C      txcase(i,numn)='STRT LINE'                                       #GB
      vcase (i,numn)=602
      i=i+1
      txcase(i,numn)='SEGMENT'
      vcase (i,numn)=605
      i=i+1
      txcase(i,numn)='SPLINE'
      vcase (i,numn)=624
      i=i+1
       txcase(i,numn)='CONTOURAGE'                                      #FR
C      txcase(i,numn)='OUTLINE'                                         #GB
      vcase (i,numn)=622
      i=i+1
       txcase(i,numn)='RAYON'                                           #FR
C      txcase(i,numn)='RADIUS'                                          #GB
      vcase (i,numn)=606
      i=i+1
      txcase(i,numn)='ANGLE'
      vcase (i,numn)=609
      i=i+1
       txcase(i,numn)='INVERSER'                                        #FR
C      txcase(i,numn)='INVERT'                                          #GB
      vcase (i,numn)=620
      i=i+1
       txcase(i,numn)='FONDRE'                                          #FR
C      txcase(i,numn)='MERGE'                                           #GB
      vcase (i,numn)=626
      i=i+1
       txcase(i,numn)='CHANGER'                                         #FR
C      txcase(i,numn)='CHANGE'                                          #GB
      vcase (i,numn)=623
      i=i+1
      txcase(i,numn)='IDEM'
      vcase (i,numn)=615
      i=i+1
       txcase(i,numn)='NOMBRE'                                          #FR
C      txcase(i,numn)='NUMBER'                                          #GB
      vcase (i,numn)=616
      i=i+1
       txcase(i,numn)='TRANSLAT'                                        #FR
C      txcase(i,numn)='TRANSLAT'                                        #GB
      vcase (i,numn)=612
      i=i+1
       txcase(i,numn)='HOMOTHETIE'                                      #FR
C      txcase(i,numn)='HOMOTHETY'                                       #GB
      vcase (i,numn)=614
      do 4 j=1,i
        flcase (j,numn)=.true.
4     continue
c     nombre de lignes
      cmenu(1,numn)=2
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
 
c             ---------  menu 5 (application 1 ) (en haut) --------
      numn=5
c     nom de ce menu
      txmenu(numn)='APPLICATION_1'
      i = 1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
      i=i+1
      txcase(i,numn)=' '
      vcase (i,numn)=0
 
      do 5 j=1,i
        flcase (j,numn)=.true.
5     continue
c     nombre de lignes
      cmenu(1,numn)=2
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
 
 
c             ---------  menu 6 (application 2 ) (en haut) --------
      numn=6
c     nom de ce menu
      txmenu(numn)='MAILLAGE'
 
      i=1
       txcase(i,numn)='LIGNE'                                           #FR
C      txcase(i,numn)='LINE'                                            #GB
      vcase (i,numn)=701
      i=i+1
       txcase(i,numn)='COMPOSANTE'                                      #FR
C      txcase(i,numn)='COMPONENT'                                       #GB
      vcase (i,numn)=710
      i=i+1
       txcase(i,numn)='DEFISSURE'                                       #FR
C      txcase(i,numn)='UNCRACK'                                         #GB
      vcase (i,numn)=723
      i=i+1
       txcase(i,numn)='RAISON'                                          #FR
C      txcase(i,numn)='RATIO'                                           #GB
      vcase (i,numn)=716
      i=i+1
       txcase(i,numn)='REF_NOEUD'                                       #FR
C      txcase(i,numn)='NODE_REF'                                        #GB
      vcase (i,numn)=705
      i=i+1
       txcase(i,numn)='REF_DOMAIN'                                      #FR
C      txcase(i,numn)='DOMAIN_REF'                                      #GB
      vcase (i,numn)=717
      i=i+1
       txcase(i,numn)='DEF DOMAI'                                       #FR
C      txcase(i,numn)='DOMAIN DEF'                                      #GB
      vcase (i,numn)=714
      i=i+1
      txcase(i,numn)='QUADRANGLE'
      vcase (i,numn)=704
      i=i+1
       txcase(i,numn)='REGULIER'                                        #FR
C      txcase(i,numn)='REGULAR'                                         #GB
      vcase (i,numn)=707
      i=i+1
       txcase(i,numn)='RETIRER'                                         #FR
C      txcase(i,numn)='REMOVE'                                          #GB
      vcase (i,numn)=719
      i=i+1
       txcase(i,numn)='VOIR'                                            #FR
C      txcase(i,numn)='SHOW'                                            #GB
      vcase (i,numn)=713
      i=i+1
       txcase(i,numn)='GENERER'                                         #FR
C      txcase(i,numn)='GENERATE'                                        #GB
      vcase (i,numn)=708
      i=i+1
      txcase(i,numn)='DOMAINE'
      vcase (i,numn)=711
      i=i+1
       txcase(i,numn)='TOUT'                                            #FR
C      txcase(i,numn)='ALL'                                             #GB
      vcase (i,numn)=718
      i=i+1
       txcase(i,numn)='FISSURE '                                        #FR
C      txcase(i,numn)='CRACK'                                           #GB
      vcase (i,numn)=722
      i=i+1
      txcase(i,numn)='Nb_INTERVAL'
      vcase (i,numn)=702
      i=i+1
       txcase(i,numn)='REF_LIGNE'                                       #FR
C      txcase(i,numn)='LINE_REF'                                        #GB
      vcase (i,numn)=706
      i=i+1
      txcase(i,numn)='Lg_INTERVAL'
      vcase (i,numn)=721
      i=i+1
       txcase(i,numn)='INTERIEUR'                                       #FR
C      txcase(i,numn)='INTERIOR'                                        #GB
      vcase (i,numn)=712
      i=i+1
       txcase(i,numn)='TRIANGLES'                                       #FR
C      txcase(i,numn)='TRIANGLES'                                       #GB
      vcase (i,numn)=703
      i=i+1
C      txcase(i,numn)='COINS'                                           #GB
       txcase(i,numn)='CORNERS'                                         #FR
      vcase (i,numn)=709
      i=i+1
       txcase(i,numn)='VERIFIER'                                        #FR
C      txcase(i,numn)='VERIFY'                                          #GB
      vcase (i,numn)=715
      i=i+1
       txcase(i,numn)='BANDES'                                          #FR
C      txcase(i,numn)='STRIP'                                           #GB
      vcase (i,numn)=744
      i=i+1
      txcase(i,numn)='Gen. Base'
      vcase (i,numn)=720
      do 6 j=1,i
        if(vcase(j,numn).ne.0)then
          flcase (j,numn)=.true.
        endif
6     continue
c     nombre de lignes
      cmenu(1,numn)=2
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
c             ---------  menu 7 (application 3 ) (en haut) --------
      numn=7
c     nom de ce menu
      txmenu(numn)='MESH_PTG'
      i=1
c------------- premiere  ligne  ---------

       txcase(i,numn)='REGULARISER'                                     #FR
C      txcase(i,numn)='REGULARIZE'                                      #GB
      vcase (i,numn)=802
      i=i+1
      txcase(i,numn)='DELAUNAY'
      vcase (i,numn)=803
      i=i+1
       txcase(i,numn)='AJOUTER'                                         #FR
C      txcase(i,numn)='ADD'                                             #GB
      vcase (i,numn)=804
      i=i+1
       txcase(i,numn)='BOUGER'                                          #FR
C      txcase(i,numn)='MOVE'                                            #GB
      vcase (i,numn)=805
      i=i+1
       txcase(i,numn)='SUPPRIMER'                                       #FR
C      txcase(i,numn)='SUPRESS'                                         #GB
      vcase (i,numn)=806
      i=i+1
       txcase(i,numn)='RETOURNER'                                       #FR
C      txcase(i,numn)='SWAP'                                            #GB
      vcase (i,numn)=817
      i=i+1
      txcase(i,numn)='MODIF_REF'
      vcase (i,numn)=812
      i=i+1
       txcase(i,numn)='FISSURE'                                         #FR
C      txcase(i,numn)='CRACK'                                           #GB
      vcase (i,numn)=814
      i=i+1
       txcase(i,numn)='TRIANGULER'                                      #FR
C      txcase(i,numn)='TRIANGULATE'                                     #GB
      vcase (i,numn)=818
      i=i+1
       txcase(i,numn)='ANGLE MIN'                                       #FR
C      txcase(i,numn)='MIN ANGLE'                                       #GB
      vcase (i,numn)=820
      i=i+1
      txcase(i,numn)='MARK ELEMENT'
      vcase (i,numn)=822

c------------- seconde ligne 
 
      i=i+1
       txcase(i,numn)='RENUMEROTER'                                     #FR
C      txcase(i,numn)='RENUMBER'                                        #GB
      vcase (i,numn)=816
      i=i+1
       txcase(i,numn)='TOUT'                                            #FR
C      txcase(i,numn)='ALL'                                             #GB
      vcase (i,numn)=813
      i=i+1
       txcase(i,numn)='ORIGINAUX'                                       #FR
C      txcase(i,numn)='ORIGINALS'                                       #GB
      vcase (i,numn)=815
      i=i+1
       txcase(i,numn)='EVALUER'                                         #FR
C      txcase(i,numn)='EVALUATE'                                        #GB
      vcase (i,numn)=811
      i=i+1
      txcase(i,numn)='ROTATION'
      vcase (i,numn)=807
      i=i+1
      txcase(i,numn)='TRANSLATION'
      vcase (i,numn)=808
      i=i+1
       txcase(i,numn)='SYMETRIE'                                        #FR
C      txcase(i,numn)='SYMMETRY'                                        #GB
      vcase (i,numn)=809
      i=i+1
       txcase(i,numn)='HOMOTHETIE'                                      #FR
C      txcase(i,numn)='HOMOTHETY'                                       #GB
      vcase (i,numn)=810
      i=i+1
       txcase(i,numn)='QUADRANGULER'                                    #FR
C      txcase(i,numn)='QUADRANGULATE'                                   #GB
      vcase (i,numn)=819
      i=i+1
       txcase(i,numn)='ANGLE MAX'                                       #FR
C      txcase(i,numn)='MAX ANGLE'                                       #GB
      vcase (i,numn)=821

      i=i+1
       txcase(i,numn)='FRONTIERE'                                       #FR
C      txcase(i,numn)='BOUNDARY'                                        #GB
      vcase (i,numn)=823
 
      do 7 j=1,i
        flcase (j,numn)= vcase(j,numn).ne.0
7     continue
c     nombre de lignes
      cmenu(1,numn)=2
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
c                 ---------  menu  (types a designer)(en bas)  (mxmenu-4
c                                (pour  maillage)
      numn=mxmenu-4
c     nom de ce menu
      txmenu(numn)='DESIGN_MAILLAGE'
 
      i=1
      txcase(i, numn)='POINT/p'
      vcase (i, numn)=p
      i=i+1
      txcase(i, numn)='ARC/a'
      vcase (i, numn)=a
      i=i+1
      txcase(i, numn)='SEGMENT/s'
      vcase (i, numn)=s
      i=i+1
      txcase(i, numn)='SPLINE/~'
      vcase (i, numn)=spl
      i=i+1
       txcase(i,numn)='P MOUSE/m'                                       #FR
C      txcase(i,numn)='MOUSE P/m'                                       #GB
      vcase (i, numn)=ptabl
      i=i+1
       txcase(i,numn)='PT XY/x'                                         #FR
C      txcase(i,numn)='XY PT /x'                                        #GB
      vcase (i, numn)=ptxy
      i=i+1
       txcase(i,numn)='Fi_XY/<'                                         #FR
C      txcase(i,numn)='XY FILE/<'                                       #GB
      vcase (i, numn)=filexy
      i=i+1
       txcase(i,numn)='QLCONQ/q'                                        #FR
C      txcase(i,numn)='ANY/q'                                           #GB
      vcase (i, numn)=qlconq
      i=i+1
       txcase(i,numn)='+ PROCHE\\p'                                     #FR
C      txcase(i,numn)='NEAREST ^n'                                      #GB
      vcase (i, numn)=plupro
      i=i+1
       txcase(i,numn)='EXTREM\\e'                                       #FR
C      txcase(i,numn)='EXTREM ^e'                                       #GB
      vcase (i, numn)=extrem
 
c       ... ne pas affecter 306 car c'est '=' il est defini dans calcule
      do 14 j=1,i
        flcase (j,numn)=.true.
14    continue
c     nombre de lignes
      cmenu(1,numn)=1
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
 
c             -------- designation (suite pour hecht) (mxmenu -3) (en ba
      numn=mxmenu-3
c     nom de ce menu
      txmenu(numn)='DESIGN_MSHPTG'
 
      i=1
       txcase(i,numn)='SOMMET/v'                                        #FR
C      txcase(i,numn)='VERTEX/v'                                        #GB
      vcase (i,numn)=sommet
      i=i+1
       txcase(i,numn)='ARETE/l'                                         #FR
C      txcase(i,numn)='EDGE/l'                                          #GB
      vcase (i,numn)=arete
      i=i+1
      txcase(i,numn)='ELEMENT/f'
      vcase (i,numn)=triang
      i=i+1
      txcase(i,numn)='S_DOM/r'
      vcase (i,numn)=sousdo
      i=i+1
      txcase(i,numn)='ARC/a'
      vcase (i,numn)=a
      i=i+1
      txcase(i,numn)='SEGMENT/s'
      vcase (i,numn)=s
      i=i+1
      txcase(i,numn)='SPLINE/~'
      vcase (i,numn)=spl
      i=i+1
       txcase(i,numn)='P MOUSE/m'                                       #FR
C      txcase(i,numn)='MOUSE P/m'                                       #GB
      vcase (i,numn)=ptabl
      i=i+1
       txcase(i,numn)='PT XY/x'                                         #FR
C      txcase(i,numn)='XY PT/x'                                         #GB
      vcase (i,numn)=ptxy
      i=i+1
       txcase(i,numn)='Fi_XY/<'                                         #FR
C      txcase(i,numn)='XY FILE/<'                                       #GB
      vcase (i, numn)=filexy
      i=i+1
       txcase(i,numn)='QLCONQ/q'                                        #FR
C      txcase(i,numn)='ANY/q'                                           #GB
      vcase (i,numn)=qlconq
      i=i+1
       txcase(i,numn)='+ PROCHE\\p'                                     #FR
C      txcase(i,numn)='NEAREST ^n'                                      #GB
      vcase (i,numn)=plupro
      i=i+1
       txcase(i,numn)='EXTERM \\e'                                      #FR
C      txcase(i,numn)='EXTERM ^e'                                       #GB
      vcase (i,numn)=extrem
      i=i+1
       txcase(i,numn)='CENTRE\\c'                                       #FR
C      txcase(i,numn)='CENTER ^c'                                       #GB
      vcase (i, numn)=centre
      i=i+1
       txcase(i,numn)='MILIEU\\m'                                       #FR
C      txcase(i,numn)='MIDLLE ^m'                                       #GB
      vcase (i, numn)=milieu
c       ... ne pas affecter 306 car c'est '=' il est defini dans calcule
      do 13 j=1,i
        flcase (j,numn)=.true.
13    continue
c     nombre de lignes
      cmenu(1,numn)=1
c     nombre de colonnes
      cmenu(2,numn)=i/cmenu(1,numn)
      if(mod(i,cmenu(1,numn)).ne.0)then
        cmenu(2,numn)=cmenu(2,numn)+1
      endif
 
c             -------- menux (mxmenu-2) (calculette zone affichage) 
      numn=mxmenu-2
c     nom de ce menu
      txmenu(numn)=' '
      flcase (1,numn)=.true.
c     nombre de lignes
      cmenu(1,numn)=1
c     nombre de colonnes
      cmenu(2,numn)=1

c             -------- menux (mxmenu-1) (calculette fonctions) (a droite
      numn=mxmenu-1
c     nom de ce menu
      txmenu(numn)='F_CALCULETTE'
 
      txcase(1,numn)='SIN'
      vcase(1,numn)=9501
      txcase(2,numn)='COS'
      vcase(2,numn)=9502
      txcase(3,numn)='TAN'
      vcase(3,numn)=9503
      txcase(4,numn)='ATAN'
      vcase(4,numn)=9504
      txcase(5,numn)='ATAN2'
      vcase(5,numn)=9505
      txcase(6,numn)='EXP'
      vcase(6,numn)=9506
      txcase(7,numn)='LOG'
      vcase(7,numn)=9507
      txcase(8,numn)='LOG10'
      vcase(8,numn)=9508
      txcase(9,numn)='SQRT'
      vcase(9,numn)=9509
      txcase(10,numn)='MOD'
      vcase(10,numn)=9510
      txcase(11,numn)='ABS'
      vcase(11,numn)=9511
      txcase(12,numn)='SIGN'
      vcase(12,numn)=9512
      txcase(13,numn)='INT'
      vcase(13,numn)=9513
      txcase(14,numn)='NINT'
      vcase(14,numn)=9514
      txcase(15,numn)='MIN'
      vcase(15,numn)=9515
      txcase(16,numn)='MAX'
      vcase(16,numn)=9516
 
c     nombre de lignes
      cmenu(1,numn)=9
c     nombre de colonnes
      cmenu(2,numn)=2
 
      txcase(cmenu(1,numn)*cmenu(2,numn),numn)='POP'
      vcase(cmenu(1,numn)*cmenu(2,numn),numn)=9599
      do 98 i=1,16
        flcase(i,numn)=.true.
98    continue
      flcase(cmenu(1,numn)*cmenu(2,numn),numn)=.true.
 
c             -------- menux (mxmenu)   (calculette numerique) (a droite
      numn=mxmenu
c     nom de ce menu
      txmenu(numn)='N_CALCULETTE'
 
      txcase(1,numn)='1'
      vcase(1,numn)=9001
      txcase(2,numn)='2'
      vcase(2,numn)=9002
      txcase(3,numn)='3'
      vcase(3,numn)=9003
      txcase(4,numn)='4'
      vcase(4,numn)=9004
      txcase(5,numn)='5'
      vcase(5,numn)=9005
      txcase(6,numn)='6'
      vcase(6,numn)=9006
      txcase(7,numn)='7'
      vcase(7,numn)=9007
      txcase(8,numn)='8'
      vcase(8,numn)=9008
      txcase(9,numn)='9'
      vcase(9,numn)=9009
      txcase(10,numn)='0'
      vcase(10,numn)=9000
      txcase(11,numn)='='
      vcase(11,numn)=306
      txcase(12,numn)='+'
      vcase(12,numn)=9012
      txcase(13,numn)='-'
      vcase(13,numn)=9013
      txcase(14,numn)='*'
      vcase(14,numn)=9014
      txcase(15,numn)='/'
      vcase(15,numn)=9015
      txcase(16,numn)='.'
      vcase(16,numn)=9016
      txcase(17,numn)='C'
      vcase(17,numn)=9017
      txcase(18,numn)='|'
      vcase(18,numn)=9018
      txcase(19,numn)='('
      vcase(19,numn)=9019
      txcase(20,numn)=')'
      vcase(20,numn)=9020
      txcase(21,numn)=','
      vcase(21,numn)=9021
      txcase(22,numn)='PI'
      vcase(22,numn)=9990
      txcase(23,numn)='Y'
      vcase(23,numn)=9991
      txcase(24,numn)='NO'
      vcase(24,numn)=9992
      txcase(25,numn)='AC'
      vcase(25,numn)=9025
      txcase(26,numn)='E'
      vcase(26,numn)=9010
      txcase(27,numn)='Ra'
      vcase(27,numn)=9100
      txcase(28,numn)='Ag'
      vcase(28,numn)=9101
      txcase(29,numn)='Lg'
      vcase(29,numn)=9102
      txcase(30,numn)='Di'
      vcase(30,numn)=9103
 
c     nombre de lignes
      cmenu(1,numn)=8
c     nombre de colonnes
      cmenu(2,numn)=4
 
      txcase(cmenu(1,numn)*cmenu(2,numn),numn)='POP'
      vcase(cmenu(1,numn)*cmenu(2,numn),numn)=9599
      do 99 i=1,30
        flcase(i,numn)=.true.
99    continue
      flcase(cmenu(1,numn)*cmenu(2,numn),numn)=.true.
      end
