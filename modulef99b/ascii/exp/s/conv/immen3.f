      SUBROUTINE IMMEN3(IMPR)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  LISTER LE MENU DE CNVAP3
C  ---    ( APN3XX )
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P-L GEORGE
C  ....................................................................
      PARAMETER (LMOTCL=29)
      CHARACTER*4 MOTCLE(LMOTCL),IN
      LOGICAL ITEST,ISORT,IMPR
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA MOTCLE/'POIN','MANU','OBJE','INTR','MA23','SU23',
     +            'TRAN','ROTA','SYMP','DILA','RECO','Q4T ',
     +            'RETR','TETR','ADPO','RENC','RENE','NUME',
     +            'SAUV','FIN ','LIRE','CONT','INTR','TUER','IMPR',
     +            'DESS','EXTR','MENU','?   '/
C
      WRITE(IMPRIM,100) LMOTCL
      IF ( IMPR ) WRITE(IMPRIM,110)
      WRITE(IMPRIM,200) MOTCLE(1)
      IF ( IMPR ) WRITE(IMPRIM,210) MOTCLE(1)
      IF ( IMPR ) WRITE(IMPRIM,120)
      WRITE(IMPRIM,200) (MOTCLE(J),J=2,5)
      IF ( IMPR ) WRITE(IMPRIM,220) (MOTCLE(J),J=2,6)
      IF ( .NOT. IMPR ) GO TO 2
    1 CONTINUE
      WRITE(IMPRIM,300)
      CALL LIBMAJ(IN)
      CALL REPONS(IN,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( .NOT. ITEST ) GO TO 5
    2 CONTINUE
      IF ( IMPR ) WRITE(IMPRIM,130)
      WRITE(IMPRIM,200) (MOTCLE(J),J=7,14)
      IF ( IMPR ) WRITE(IMPRIM,230) (MOTCLE(J),J=7,14)
      IF ( IMPR ) WRITE(IMPRIM,140)
      WRITE(IMPRIM,200) MOTCLE(15)
      IF ( IMPR ) WRITE(IMPRIM,240) MOTCLE(15)
      IF ( .NOT. IMPR ) GO TO 4
    3 CONTINUE
      WRITE(IMPRIM,300)
      CALL LIBMAJ(IN)
      CALL REPONS(IN,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      IF ( .NOT. ITEST )GO TO 5
    4 CONTINUE
      IF ( IMPR ) WRITE(IMPRIM,150)
      WRITE(IMPRIM,200) (MOTCLE(J),J=16,17)
      IF ( IMPR ) WRITE(IMPRIM,250) (MOTCLE(J),J=16,17)
      IF ( IMPR ) WRITE(IMPRIM,160)
      WRITE(IMPRIM,200) (MOTCLE(J),J=18,29)
      IF ( IMPR ) WRITE(IMPRIM,260) (MOTCLE(J),J=18,29)
    5 WRITE(IMPRIM,400)
C
C 100 FORMAT(' ***  LIST OF THE ',I6,' KEY-WORDS OF THE ',              #GB
C    +       'PREPROCESSOR *** ')                                       #GB
C 200 FORMAT(/,4X,10(A4,4X))                                            #GB
C 110 FORMAT(/,' **  PREPARATION  **',/)                                #GB
C 210 FORMAT(/' -- ',A4,'  : GENERATION OF THE CHARACTERISTIC',         #GB
C    +       ' POINTS')                                                 #GB
C 120 FORMAT(/,' **  MESH GENERATORS  **',/)                            #GB
C 220 FORMAT(/' -- ',A4,'  : MANUAL MESH'/                              #GB
C    +       ' -- ',A4,'  : MESH A CATALOGED OBJECT'/                   #GB
C    +       ' -- ',A4,'  : INTRODUCTION OF MESH INTO C.M.'/            #GB
C    +       ' -- ',A4,'  : TRANSLATION-STACKING OF A 2D MESH'/         #GB
C    +       ' -- ',A4,'  : GENERATE A SURFACE IN THE SPACE ')          #GB
C 130 FORMAT(/,' **  MESH MODIFICATION **',/)                           #GB
C 230 FORMAT(/,' -- ',A4,'  : MESH TRANSLATION',/,                      #GB
C    +       ' -- ',A4,'  : MESH ROTATION',/,                           #GB
C    +       ' -- ',A4,'  : MESH SYMMETRISATION',/,                     #GB
C    +       ' -- ',A4,'  : MESH EXPANSION',/,                          #GB
C    +       ' -- ',A4,'  : GLUING TOGETHER OF TWO MESHES',/,           #GB
C    +       ' -- ',A4,'  : CUTTING UP OF EACH QUADRANGLE INTO 4 T',    #GB
C    +       'RIANGLES'/                                                #GB
C    +       ' -- ',A4,'  : CUTTING UP EACH ELEMENT INTO N'/            #GB
C    +       ' -- ',A4,'  : CUTTING UP OF EACH ELEMENT INTO TETRAHEDRA')#GB
C 140 FORMAT(/,' **  INTERPOLATION  **',/)                              #GB
C 240 FORMAT(/,' -- ',A4,'  : GENERATE THE NON-VERTEX  NODES')          #GB
C 150 FORMAT(/,' **  RENUMERATION  **',/)                               #GB
C 250 FORMAT(/,' -- ',A4,'  : RENUMBER THE NODES',/,                    #GB
C    +       ' -- ',A4,'  : RENUMBER THE NODES AND ELEMENTS')           #GB
C 160 FORMAT(/,' **  UTILITIES **',/)                                   #GB
C 260 FORMAT(/,' -- ',A4,'  : MODIFY THE REFERENCE NUMBER OR '          #GB
C    +        ,'SUB-DOMAIN NUMBERS',/,                                  #GB
C    +       ' -- ',A4,'  : SAVE ON A SEQUENTIAL ACCESS FILE',/,        #GB
C    +       ' -- ',A4,'  : END OF JOB',/,                              #GB
C    +       ' -- ',A4,'  : READ DATA ON ANOTHER FILE',/,               #GB
C    +       ' -- ',A4,'  : CONTROL (OR NOT) THE COHERENCE OF THE ',    #GB
C    +       'DATA',/                                                   #GB
C    +       ' -- ',A4,'  : INPUT A SEQUENTIAL D.S. NOPO INTO C.M.',/   #GB
C    +      ,' -- ',A4,'  : DELETE A (OR SEVERAL) D.S. NOPO FROM THE ', #GB
C    +       'SUPER ARRAY',/,                                           #GB
C    +       ' -- ',A4,'  : PRINT A D.S. NOPO RESIDING IN C.M.',/,      #GB
C    +       ' -- ',A4,'  : PLOT THE MESH'/                             #GB
C    +       ' -- ',A4,'  : EXTRACT A (OR SOME) REFERENCE(S)'/          #GB
C    +       ' -- ',A4,'  : LIST THIS MENU',/,                          #GB
C    +       ' -- ',A4,'  : LIST THIS MENU')                            #GB
C 300 FORMAT(//,' -- WOULD YOU LIKE THE REST OF THE LIST  (YES-NO) ?')  #GB
C 400 FORMAT(/' *****  RETURN TO PREPROCESSOR  ***** '/)                #GB
C
  100 FORMAT(' ***  LISTE DES ',I6,' MOTS CLES DU PREPROCESSEUR  *** ') #F
  200 FORMAT(/,4X,10(A4,4X))                                            #F
  110 FORMAT(/,' **  PREPARATION  **',/)                                #F
  210 FORMAT(/' -- ',A4,'  : GENERATION DES POINTS CARACTERISTIQUES')   #F
  120 FORMAT(/,' **  MAILLEURS  **',/)                                  #F
  220 FORMAT(/' -- ',A4,'  : MAILLAGE A LA MAIN'/                       #F
     +       ' -- ',A4,'  : MAILLAGE D''UN OBJET EN CATALOGUE'/         #F
     +       ' -- ',A4,'  : INTRODUCTION EN M.C. D''UN MAILLAGE'/       #F
     +       ' -- ',A4,'  : EMPILEMENT A PARTIR D''UN MAILLAGE 2D'/     #F
     +       ' -- ',A4,'  : SURFACE DANS L''ESPACE ')                   #F
  130 FORMAT(/,' **  MODIFICATIONS D'' UN MAILLAGE  **',/)              #F
  230 FORMAT(/,' -- ',A4,'  : TRANSLATION D'' UN MAILLAGE',/,           #F
     +       ' -- ',A4,'  : ROTATION D'' UN MAILLAGE',/,                #F
     +       ' -- ',A4,'  : SYMETRIE D'' UN MAILLAGE',/,                #F
     +       ' -- ',A4,'  : DILATATION D'' UN MAILLAGE',/,              #F
     +       ' -- ',A4,'  : RECOLLEMENT DE DEUX MAILLAGES',/,           #F
     +       ' -- ',A4,'  : DECOUPER CHAQUE QUADRANGLE EN 4 TRIANGLES'/ #F
     +       ' -- ',A4,'  : DECOUPER CHAQUE ELEMENT EN N'/              #F
     +       ' -- ',A4,'  : DECOUPER CHAQUE ELEMENT EN TETRAEDRES')     #F
  140 FORMAT(/,' **  INTERPOLATION  **',/)                              #F
  240 FORMAT(/,' -- ',A4,'  : GENERER LES NOEUDS NON SOMMETS')          #F
  150 FORMAT(/,' **  RENUMEROTATION  **',/)                             #F
  250 FORMAT(/,' -- ',A4,'  : RENUMEROTER LES NOEUDS',/,                #F
     +       ' -- ',A4,'  : AINSI QUE LES ELEMENTS')                    #F
  160 FORMAT(/,' **  UTILITAIRES  **',/)                                #F
  260 FORMAT(/,' -- ',A4,'  : MODIFIER LES NUMEROS DE REFERENCE OU DE ' #F
     +        ,'SOUS-DOMAINE',/,                                        #F
     +       ' -- ',A4,'  : SAUVEGARDE SUR FICHIER SEQUENTIEL',/,       #F
     +       ' -- ',A4,'  : FIN DU TRAVAIL',/,                          #F
     +       ' -- ',A4,'  : LECTURE DE DONNEES SUR UN AUTRE FICHIER',/, #F
     +       ' -- ',A4,'  : CONTROLER OU NON LA COHERENCE DES DONNEES',/#F
     +       ' -- ',A4,'  : METTRE EN M.C. UNE S.D. NOPO SEQUENTIELLE',/#F
     +      ,' -- ',A4,'  : SUPPRIMER DES TABLES UNE S.D. NOPO',/,      #F
     +       ' -- ',A4,'  : IMPRIMER UNE S.D. NOPO RESIDANT EN M.C.',/, #F
     +       ' -- ',A4,'  : DESSINER LE MAILLAGE'/                      #F
     +       ' -- ',A4,'  : EXTRAIRE UNE (OU DES) REFERENCE(S)'/        #F
     +       ' -- ',A4,'  : AFFICHER CE MENU',/,                        #F
     +       ' -- ',A4,'  : AFFICHER CE MENU')                          #F
  300 FORMAT(//,' -- VOULEZ VOUS LA SUITE DE LA LISTE  (OUI-NON) ?')    #F
  400 FORMAT(/' *****  RETOUR AU PREPROCESSEUR  ***** '/)               #F
C
      END
