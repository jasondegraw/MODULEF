      SUBROUTINE CNVOIN(NOMSD,TYPESD,IOPT,NUMERO,X,Y,Z)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : INTERROGER UNE S.D. NOPO
C   ---
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN : NOMSD : NOM DU FICHIER CONTENANT LA S.D.
C   OUT : IOPT : TYPE DE LA RECHERCHE A EFFECTUEE
C         NUMERO :
C         X,Y    :
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMSD
      CHARACTER*4 CHAR4,OUINON,TYPESD
      LOGICAL ITEST,ISORT
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100) NOMSD
    1 CONTINUE
      WRITE (IMPRIM,110) TYPESD(1:3),TYPESD(1:4)
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '0' .OR.  OUINON(1:2) .EQ. 'NO'  .OR.
     +     OUINON(1:2) .EQ. 'TA'.OR.  OUINON(1:2) .EQ. 'GE') THEN
         IOPT = 1
      ELSE IF ( OUINON(1:1).EQ.'1' .OR. OUINON(1:2).EQ.'EL' ) THEN
    2    CONTINUE
         WRITE (IMPRIM,120)
         CALL LIBMAJ(OUINON)
         IF ( OUINON(1:1) .EQ. '0') THEN
            IOPT = 2
            WRITE (IMPRIM,121)
            CALL LIBENT(NUMERO)
         ELSE IF ( OUINON(1:1) .EQ. '1') THEN
            IOPT = 3
            WRITE (IMPRIM,122)
            CALL LIBENT(NUMERO)
         ELSE IF ( OUINON(1:1) .EQ. '2') THEN
            IOPT = 4
            WRITE (IMPRIM,124)
            CALL LIBRSP(X)
            CALL LIBRSP(Y)
         ELSE IF ( OUINON(1:1) .EQ. '3') THEN
            IOPT = 5
            WRITE (IMPRIM,123)
            CALL LIBENT(NUMERO)
         ELSE
            GO TO 2
         END IF
      ELSE IF ( OUINON(1:1).EQ.'2' .OR. OUINON(1:2).EQ.'RE' ) THEN
    3    CONTINUE
         WRITE (IMPRIM,130)
         CALL LIBMAJ(OUINON)
         IF ( OUINON(1:1) .EQ. '0' ) THEN
            IOPT = 6
         ELSE IF ( OUINON(1:1) .EQ. '1' ) THEN
            IOPT = 7
         ELSE IF ( OUINON(1:1) .EQ. '2' ) THEN
            IOPT = 8
         ELSE IF ( OUINON(1:1) .EQ. '3' ) THEN
            IOPT = 9
         ELSE
            GO TO 3
         END IF
         WRITE (IMPRIM,131)
         CALL LIBENT(NUMERO)
      ELSE IF ( OUINON(1:1).EQ.'3' .OR. OUINON(1:2).EQ.'SO' .OR.
     +          OUINON(1:2).EQ.'SD' .OR. OUINON(1:2).EQ.'SU' ) THEN
         IOPT = 10
         WRITE (IMPRIM,140)
         CALL LIBENT(NUMERO)
      ELSE IF ( OUINON(1:1).EQ.'4' .OR. OUINON(1:2).EQ.'CO' ) THEN
         IOPT = 11
         WRITE (IMPRIM,122)
         CALL LIBENT(NUMERO)
      ELSE IF ( OUINON(1:1).EQ.'5' .OR. OUINON(1:3).EQ.'CON' .OR.
     +          OUINON(1:2).EQ.'IM' ) THEN
         IOPT = - 1
         WRITE (IMPRIM,150)
         CALL LIBENT(NUMERO)
      ELSE IF ( OUINON(1:1).EQ.'6' .OR. OUINON(1:3).EQ.'SUR' .OR.
     +          OUINON(1:2).EQ.'VO' .OR. OUINON(1:2).EQ.'AI') THEN
         IOPT = - 2
      ELSE IF ( OUINON(1:1).EQ.'7' .OR. OUINON(1:2).EQ.'FI' .OR.
     +          OUINON(1:1).EQ.'F' .OR. OUINON(1:2).EQ.'EN') THEN
         IOPT = 0
      ELSE
         GO TO 1
      END IF
C
C 100 FORMAT(//'  **  NAME OF THE FILE STORING THE D.S.: ',A)           #GB
C 110 FORMAT(/'  --  INFORMATION DESIRED    : '/                        #GB
C    +       '      ARRAY   ''',A3,'2''    (0) , ',                     #GB
C    +       '      ELEMENT(S)        (1) , '/                          #GB
C    +       '      REFERENCE         (2) , ',                          #GB
C    +       '      SUB-DOMAIN        (3) , '/                          #GB
C    +       '      COORDINATES       (4) , ',                          #GB
C    +       '      CONTENTS (IM',A4,') (5) , '/                        #GB
C    +       '      SURFACES  VOLUMES (6) , ',                          #GB
C    +       '      END               (7) . ')                          #GB
C 120 FORMAT('  --  PRINTOUT OF ELEMENT(S) : '/                         #GB
C    +       '      OF GIVEN NUMBER                       (0) '/        #GB
C    +       '      WITH A POINT OF GIVEN NUMBER          (1) '/        #GB
C    +       '      WITH A POINT OF GIVEN LOCATION        (2) '/        #GB
C    +       '      WITH A NODE OF GIVEN NUMBER           (3) ')        #GB
C 121 FORMAT('  --  ELEMENT NUMBER           (NUMEL)  ?')               #GB
C 122 FORMAT('  --  POINT NUMBER             (NUMPOI) ?')               #GB
C 123 FORMAT('  --  NODE NUMBER              (NUMNOE) ?')               #GB
C 124 FORMAT('  --  LOCATION CLOSE TO THE POINT (X,Y) ?')               #GB
C 130 FORMAT('  --  PRINT REFERENCE : '/                                #GB
C    +       '      POINTS CONCERNED                          (0) '/    #GB
C    +       '      NODES CONCERNED                           (1) '/    #GB
C    +       '      ELEMENTS WITH AN EDGE CONCERNED           (2) '/    #GB
C    +       '      ELEMENTS WITH A FACE OR EDGE CONCERNED    (3) ')    #GB
C 131 FORMAT('  --  REFERENCE NUMBER        (NREF ) ? ')                #GB
C 140 FORMAT('  --  ELEMENTS WITH A GIVEN SUB-DOMAIN : '/               #GB
C    +       '      SUB-DOMAIN NUMBER        (NUDSD) ? ')               #GB
C 150 FORMAT('  --  PRINT PARAMETER          (IMPRE) ? ')               #GB
C
  100 FORMAT(//'  **  NOM DU FICHIER CONTENANT LA S.D. : ',A)           #F
  110 FORMAT(/'  --  INFORMATIONS SOUHAITEES : '/                       #F
     +       '      TABLEAU ''',A3,'2''    (0) , ',                     #F
     +       '      ELEMENT(S)        (1) , '/                          #F
     +       '      REFERENCE         (2) , ',                          #F
     +       '      SOUS-DOMAINE      (3) , '/                          #F
     +       '      COORDONNEES       (4) , ',                          #F
     +       '      CONTENU (IM',A4,')  (5) , '/                        #F
     +       '      AIRES OU VOLUMES  (6) , ',                          #F
     +       '      FIN               (7) . ')                          #F
  120 FORMAT('  --  IMPRESSION  ELEMENT(S) : '/                         #F
     +       '      DE NUMERO DONNE                   (0) '/            #F
     +       '      AYANT UN POINT DE NUMERO DONNE    (1) '/            #F
     +       '      AYANT UN POINT DE POSITION DONNEE (2) '/            #F
     +       '      AYANT UN NOEUD DE NUMERO DONNE    (3) ')            #F
  121 FORMAT('  --  NUMERO DE L''ELEMENT       (NUMEL)  ?')             #F
  122 FORMAT('  --  NUMERO DU POINT          (NUMPOI) ?')               #F
  123 FORMAT('  --  NUMERO DU NOEUD          (NUMNOE) ?')               #F
  124 FORMAT('  --  POSITION VOISINE DU POINT (X,Y)   ?')               #F
  130 FORMAT('  --  IMPRESSION REFERENCE : '/                           #F
     +       '      POINTS CONCERNES                      (0) '/        #F
     +       '      NOEUDS                                (1) '/        #F
     +       '      ELEMENTS AVEC ARETE CONCERNEE         (2) '/        #F
     +       '      ELEMENTS AVEC FACE OU ARETE CONCERNE  (3) ')        #F
  131 FORMAT('  --  NUMERO DE REFERENCE     (NREF ) ? ')                #F
  140 FORMAT('  --  ELEMENTS DE SOUS-DOMAINE DONNE   : '/               #F
     +       '      NUMERO DE SOUS-DOMAINE  (NUDSD) ? ')                #F
  150 FORMAT('  --  PARAMETRE D''IMPRESSION (IMPRE) ? ')                #F
C
      END
