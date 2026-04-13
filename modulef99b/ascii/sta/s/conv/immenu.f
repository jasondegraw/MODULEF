      SUBROUTINE IMMENU(IMPR)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  LISTER LE MENU DE CNVAPN
C  ---    ( PREPROCESSEUR APNOXX )
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P-L GEORGE
C  ....................................................................
      PARAMETER (LMOTCL=36)
      CHARACTER*4 MOTCLE(LMOTCL),IN
      LOGICAL ITEST,ISORT,IMPR
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA MOTCLE/'COUR','POIN','LIGN','QUAC','TRIC','TRIA','TRIH',
     +            'MANU','BARR','OBJE','TRAN','ROTA','SYMD','DILA',
     +            'RECO','Q4T ','RETR','AFFL','REGU','AIGU','ADPO',
     +            'RENC','RENE','COUL','NUME','SAUV','FIN ','LIRE',
     +            'CONT','INTR','TUER','IMPR','MENU','DESS','EXTR',
     +            '?   '/
C
      WRITE(IMPRIM,100) LMOTCL
      IF ( IMPR ) WRITE(IMPRIM,110)
      WRITE(IMPRIM,200) (MOTCLE(J),J=1,3)
      IF ( IMPR ) WRITE(IMPRIM,210) (MOTCLE(J),J=1,3)
      IF ( IMPR ) WRITE(IMPRIM,120)
      WRITE(IMPRIM,200) (MOTCLE(J),J=4,10)
      IF ( IMPR ) WRITE(IMPRIM,220) (MOTCLE(J),J=4,10)
      IF ( .NOT. IMPR ) GO TO 2
    1 CONTINUE
      WRITE(IMPRIM,300)
      CALL LIBMAJ(IN)
      CALL REPONS(IN,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( .NOT. ITEST ) GO TO 5
    2 CONTINUE
      IF ( IMPR ) WRITE(IMPRIM,130)
      WRITE(IMPRIM,200) (MOTCLE(J),J=11,20)
      IF ( IMPR ) WRITE(IMPRIM,230) (MOTCLE(J),J=11,20)
      IF ( IMPR ) WRITE(IMPRIM,140)
      WRITE(IMPRIM,200) MOTCLE(21)
      IF ( IMPR ) WRITE(IMPRIM,240) MOTCLE(21)
      IF ( .NOT. IMPR ) GO TO 4
    3 CONTINUE
      WRITE(IMPRIM,300)
      CALL LIBMAJ(IN)
      CALL REPONS(IN,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      IF ( .NOT. ITEST )GO TO 5
    4 CONTINUE
      IF ( IMPR ) WRITE(IMPRIM,150)
      WRITE(IMPRIM,200) (MOTCLE(J),J=22,24)
      IF ( IMPR ) WRITE(IMPRIM,250) (MOTCLE(J),J=22,24)
      IF ( IMPR ) WRITE(IMPRIM,160)
      WRITE(IMPRIM,200) (MOTCLE(J),J=25,34)
      WRITE(IMPRIM,200) (MOTCLE(J),J=35,36)
      IF ( IMPR ) WRITE(IMPRIM,260) (MOTCLE(J),J=25,36)
    5 WRITE(IMPRIM,400)
C
C 100 FORMAT(' *****  LIST OF THE ',I6,' KEYWORDS OF THE ',             #GB
C    +        'PREPROCESSOR  ***** ')                                   #GB
C 200 FORMAT(/,4X,10(A4,4X))                                            #GB
C 110 FORMAT(/,' **  PREPARATION  **')                                  #GB
C 210 FORMAT(/' -- ',A4,'  : GENERATION OF THE CHARACTERISTIC CURVES'/  #GB
C    +       ' -- ',A4,'  : GENERATION OF THE CHARACTERISTIC POINTS'/   #GB
C    +       ' -- ',A4,'  : GENERATION OF THE CHARACTERISTIC LINES')    #GB
C 120 FORMAT(/,' **  MESH GENERATION  **')                              #GB
C 220 FORMAT(/,' -- ',A4,'  : MESH A ''QUADRANGLE'''/                   #GB
C    +       ' -- ',A4,'  : MESH A ''TRIANGLE'' '/                      #GB
C    +       ' -- ',A4,'  : MESH ANY DOMAIN  ( FRONTAL )'/              #GB
C    +       ' -- ',A4,'  : MESHES ANY DOMAIN ( VORONOI )'/             #GB
C    +       ' -- ',A4,'  : MANUAL MESH'/                               #GB
C    +       ' -- ',A4,'  : MESH IN SEGMENTS'/                          #GB
C    +       ' -- ',A4,'  : MESH A CATALOGUED OBJET ')                  #GB
C 130 FORMAT(/,' **  MODIFICATION OF A MESH  **')                       #GB
C 230 FORMAT(/,' -- ',A4,'  : MESH TRANSLATION '/                       #GB
C    +       ' -- ',A4,'  : MESH ROTATION '/                            #GB
C    +       ' -- ',A4,'  : MESH SYMMETRISATION'/                       #GB
C    +       ' -- ',A4,'  : MESH EXPANSION '/                           #GB
C    +       ' -- ',A4,'  : GLUING TOGETHER OF TWO MESHES'/             #GB
C    +       ' -- ',A4,'  : CUTTING UP OF EACH QUADRANGLE INTO 4 T',    #GB
C    +       'RIANGLES'/                                                #GB
C    +       ' -- ',A4,'  : CUTTING UP OF EACH ELEMENT IN N**2 ',       #GB
C    +       'ELEMENTS'/                                                #GB
C    +       ' -- ',A4,'  : MESH REFINEMENT'/                           #GB
C    +       ' -- ',A4,'  : MESH REGULARIATION'/                        #GB
C    +       ' -- ',A4,'  : SUPPRESSING THE OBTUSE ANGLES')             #GB
C 140 FORMAT(/,' **  INTERPOLATION  **')                                #GB
C 240 FORMAT(/,' -- ',A4,'  : GENERATE THE NON-VERTEX NODES')           #GB
C 150 FORMAT(/,' **  RENUMERATION  **')                                 #GB
C 250 FORMAT(/,' -- ',A4,'  : RENUMBERING OF NODES'/                    #GB
C    +       ' -- ',A4,'  : RENUMBERING OF NODES AND ELEMENTS'/         #GB
C    +       ' -- ',A4,'  : COLOURING ELEMENTS')                        #GB
C 160 FORMAT(/,' **  FACILITIES  **')                                   #GB
C 260 FORMAT(/,' -- ',A4,'  : MODIFICATION OF REFERENCE NUMBERS OR '    #GB
C    +        ,'SUB-DOMAIN NUMBERS'/                                    #GB
C    +       ' -- ',A4,'  : SAVE ON A SEQUENTIAL ACCESS FILE'/          #GB
C    +       ' -- ',A4,'  : END OF JOB'/                                #GB
C    +       ' -- ',A4,'  : READ DATA ON ANOTHER FILE'/                 #GB
C    +       ' -- ',A4,'  : CHECKS COMPATIBILLITY OF DATA ( OR NOT )'/  #GB
C    +       ' -- ',A4,'  : INPUT A D.S. NOPO INTO M.C.'/               #GB
C    +      ,' -- ',A4,'  : DELETE A D.S. NOPO FROM THE SUPER ARRAY'/   #GB
C    +       ' -- ',A4,'  : PRINT A D.S. NOPO RESIDING IN CORE '/       #GB
C    +       ' -- ',A4,'  : LIST THIS MENU'/                            #GB
C    +       ' -- ',A4,'  : PLOT THE MESH'/                             #GB
C    +       ' -- ',A4,'  : EXTRACTION OF REFERENCES '/                 #GB
C    +       ' -- ',A4,'  : LIST THE MENU')                             #GB
C 300 FORMAT(//,' -- WOULD YOU LIKE THE REST OF THIS LIST (YES-NO) ?')  #GB
C 400 FORMAT(/' *****  RETURN TO THE PREPROCESSOR  ***** '/)            #GB
C
  100 FORMAT(' *****  LISTE DES ',I6,' MOTS CLES DU PREPROCESSEUR  ',   #F
     +       '***** ')                                                  #F
  200 FORMAT(/,4X,10(A4,4X))                                            #F
  110 FORMAT(/,' **  PREPARATION  **'/)                                 #F
  210 FORMAT(/' -- ',A4,'  : GENERATION DES COURBES CARACTERISTIQUES'/  #F
     +       ' -- ',A4,'  : GENERATION DES POINTS CARACTERISTIQUES'/    #F
     +       ' -- ',A4,'  : GENERATION DES LIGNES CARACTERISTIQUES')    #F
  120 FORMAT(/,' **  MAILLEURS  **'/)                                   #F
  220 FORMAT(/,' -- ',A4,'  : MAILLAGE D''UN ''QUADRANGLE''',           #F
     +                                      ' (TRANSPORT-PROJECTION)'/  #F
     +       ' -- ',A4,'  : MAILLAGE D''UN ''TRIANGLE'' (IDEM)'/        #F
     +   ' -- ',A4,'  : MAILLAGE D''UN DOMAINE QUELCONQUE (FRONTAL)'/   #F
     +   ' -- ',A4,'  : MAILLAGE D''UN DOMAINE QUELCONQUE (VORONOI)'/   #F
     +       ' -- ',A4,'  : MAILLAGE A LA MAIN'/                        #F
     +       ' -- ',A4,'  : MAILLAGE EN SEGMENTS'/                      #F
     +       ' -- ',A4,'  : MAILLAGE D''UN OBJET EN CATALOGUE')         #F
  130 FORMAT(/,' **  MODIFICATIONS D''UN MAILLAGE  **'/)                #F
  230 FORMAT(/,' -- ',A4,'  : TRANSLATION D''UN MAILLAGE'/              #F
     +       ' -- ',A4,'  : ROTATION D''UN MAILLAGE'/                   #F
     +       ' -- ',A4,'  : SYMETRIE D''UN MAILLAGE'/                   #F
     +       ' -- ',A4,'  : DILATATION D''UN MAILLAGE'/                 #F
     +       ' -- ',A4,'  : RECOLLEMENT DE DEUX MAILLAGES'/             #F
     +       ' -- ',A4,'  : DECOUPER CHAQUE QUADRANGLE EN 4 TRIANGLES'/ #F
     +       ' -- ',A4,'  : DECOUPER CHAQUE ELEMENT EN N**2 ELEMENTS'/  #F
     +       ' -- ',A4,'  : AFFINER LOCALEMENT UN MAILLAGE'/            #F
     +       ' -- ',A4,'  : REGULARISER LES TRIANGLES D''UN MAILLAGE'/  #F
     +       ' -- ',A4,'  : RENDRE AIGU LES ANGLES D''UN MAILLAGE')     #F
  140 FORMAT(/,' **  INTERPOLATION  **'/)                               #F
  240 FORMAT(/,' -- ',A4,'  : GENERER LES NOEUDS NON SOMMETS')          #F
  150 FORMAT(/,' **  RENUMEROTATION  **'/)                              #F
  250 FORMAT(/,' -- ',A4,'  : RENUMEROTER LES NOEUDS'/                  #F
     +       ' -- ',A4,'  : AINSI QUE LES ELEMENTS'/                    #F
     +       ' -- ',A4,'  : COLORIER LES ELEMENTS')                     #F
  160 FORMAT(/,' **  UTILITAIRES  **'/)                                 #F
  260 FORMAT(/,' -- ',A4,'  : MODIFIER LES NUMEROS DE REFERENCE OU DE ' #F
     +        ,'SOUS-DOMAINE'/                                          #F
     +       ' -- ',A4,'  : SAUVEGARDE SUR FICHIER SEQUENTIEL'/         #F
     +       ' -- ',A4,'  : FIN DU TRAVAIL'/                            #F
     +       ' -- ',A4,'  : LECTURE DE DONNEES SUR UN AUTRE FICHIER'/   #F
     +       ' -- ',A4,'  : CONTROLER OU NON LA COHERENCE DES DONNEES'/ #F
     +       ' -- ',A4,'  : METTRE EN M.C. UNE S.D. NOPO SEQUENTIELLE'/ #F
     +      ,' -- ',A4,'  : SUPPRIMER DES TABLES UNE S.D. NOPO'/        #F
     +       ' -- ',A4,'  : IMPRIMER UNE S.D. NOPO RESIDANT EN M.C.'/   #F
     +       ' -- ',A4,'  : AFFICHER CE MENU'/                          #F
     +       ' -- ',A4,'  : DESSINER LE MAILLAGE'/                      #F
     +       ' -- ',A4,'  : EXTRAIRE UNE (OU DES) REFERENCE(S)'/        #F
     +       ' -- ',A4,'  : AFFICHER LE MENU')                          #F
  300 FORMAT(//,' -- VOULEZ VOUS LA SUITE DE LA LISTE  (OUI-NON) ?')    #F
  400 FORMAT(/' *****  RETOUR AU PREPROCESSEUR  ***** '/)               #F
C
      END
