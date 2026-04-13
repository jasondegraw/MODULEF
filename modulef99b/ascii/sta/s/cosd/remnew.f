      SUBROUTINE  REMNEW(M,MILFOR,TAR,TARR,L1TAR,L2TAR,NDSDE,NPROV,
     +                   NOPT,X,NDIM,NPO,I1,NARL,IA,NBGROU,NTYPE,LSUP,
     +                   FORCE,MILIEU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  REMNEWR LES TABLEAUX DES CONSTANTES DU MATERIAU A PARTIR DES
C  ----   S.D  MILI ET FORC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     MILFOR  : ADRESSE DU TABLEAU CONCERNE
C     TAR     : TABLEAU A REMNEWR
C     TARR    : TABLEAU A REMNEWR (DONNEES POUR LA RIGIDITE)
C     L1TAR + L2TAR 
C             : NOMBRE DE MOTS DU TABLEAU TAR
C     NDSDE   : NUMERO DE SOUS-DOMAINE OU DE REFERENCE
C     NPROV   : 1      MILI   CLASSIQUE
C               2      FORC   CLASSIQUE
C               3 THER MILI + DIRAC
C               4 THER FORC + DIRAC
C               5 ELAS MILI + DIRAC
C               6 ELAS FORC + DIRAC
C     NOPT    : TYPE DU MATERIAU  >0 ISOTROPE -   <0 ANISOTROPE
C     X       : COORDONNEES DES NPO SOMMETS DE L ELEMENT COURANT
C     I1      : ADRESSE RELATIVE DANS TAR
C     IA      : ADRESSE DANS MAIL ( CF S.D. MAIL ) DU DEBUT DE L ELEMENT
C     NARL    : NUMERO DE L ARETE ( NUMEROTATION LOCALE ) DE L ELEMENT
C     NTYPE   : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C     FORCE, MILIEU : SOUS-PROGRAMMES CALCULANT LES DONNEES PHYSIQUES 
C                     DU PROBLEME
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : MARINA ROTTMAN  ** INRIA **  1977
C                                 MODIFIE 1990
C  ...................................................................
      CHARACTER*4 CHAR4
      INTEGER TAR,TARR, L1TAR, L2TAR, LTAR
      DIMENSION  M(*),X(NPO,*),TAR(*),TARR(*),MILFOR(7,*) ,NOPT(LSUP)
      EXTERNAL FORCE,MILIEU
  200 FORMAT(' ** WARNING REMNEW : S-D OU REFERENCE ',I3,
     +       ' NON DECRIT , VALEURS MISES A 0')
  300 FORMAT(' ADRESSE : ',I5,' NOM : ',A4)
  100 FORMAT(' %% ERREUR REMNEW : LE TABLEAU ',A4,' N EST PAS TROUVE')
  101 FORMAT(' %% ERREUR REMNEW : ADRESSE DANS MILI / FORC : ',I6)
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      LTAR = L1TAR + L2TAR
      IF( LTAR .EQ. 0 ) RETURN
      IMPR1 = IABS(IMPRE)
      IF ( NBGROU .LT. 0 ) NBGROU = - NBGROU
      DO 2 I=1,NBGROU
         II   = I
         IF ( NDSDE .EQ. MILFOR(1,I))  GO TO 1
    2 CONTINUE
      IF( IMPR1 .GE. 8 ) WRITE (IMPRIM,200) NDSDE
      RETURN
    1 CONTINUE
C
C     TABLEAU V IL Y A DES RENSEIGNEMENTS POUR MASSE,RAIDEUR
C                              DANS CET ORDRE
C    CODE DE TRAITEMENT
C    ------------------
      ITRAIT = MILFOR(5,II)
C     ------    UN TABLEAU   ------
      IF ( ITRAIT .EQ. 1 ) THEN
         CALL TROUVE(NYP,CHAR4(MILFOR(6,II)),IAT,L,NUMC,M)
         IF ( IAT .EQ. 0 ) THEN
            WRITE (IMPRIM,100)  MILFOR(6,II)
            IF( IMPRE .LT. 0 ) WRITE (IMPRIM,101) IAT
            STOP
         END IF
         IF( IMPRE .LE. -3 ) WRITE (IMPRIM,300) IAT, MILFOR(6,II)
         IADEB = MILFOR(7,II)+I1-1+IAT
         IMI   = 0
C    ON A BESOIN DU NUMERO DE LA FACE OU DE L'ARETE OU DU NOEUD 
C    CONSIDERE
            IF( MILFOR(3,II) .NE. 0 )  IMI = IMI+(MILFOR(3,II)-1)*LTAR 
C      ON REMPLIT LA PREMIERE PARTIE DU TABLEAU TAR
         IF (L1TAR .GT. 0) THEN
            DO 12 LV =1,LSUP
            DO 13 I=1,L1TAR
               TAR(I+IMI) = M(IADEB+I-1)
   13       CONTINUE
            IMI = IMI+L1TAR
   12       CONTINUE
         ENDIF
C      ON REMPLIT LA DEUXIEME PARTIE DU TABLEAU TAR
         IF (L2TAR .GT. 0) THEN
            IMI = 0
CCCC   A VERIFIER
C    ON A BESOIN DU NUMERO DE LA FACE OU DE L'ARETE OU DU NOEUD 
C    CONSIDERE
            IF( MILFOR(3,II) .NE. 0 )  IMI = IMI+(MILFOR(3,II)-1)*LTAR 
            IADEB = IADEB + L1TAR
            DO 22 LV =1,LSUP
            DO 23 I=1,L2TAR
               TARR(I+IMI) = M(IADEB+I-1)
   23       CONTINUE
            IMI = IMI+L2TAR
   22       CONTINUE
         ENDIF
C     ------   UN SOUS-PROGRAMME   ------
      ELSE IF ( ITRAIT .EQ. 2 ) THEN
         IF (NPROV.EQ.1 .OR. NPROV.EQ.3 .OR. NPROV.EQ.5) THEN
            CALL MILIEU(M,MILFOR(6,II),X,NDIM,NPO,TAR,LTAR,LSUP,
     +                  MILFOR(7,II),I1,NARL,IA)
         ELSE
            CALL FORCE(M,MILFOR(6,II),X,NDIM,NPO,TAR,LTAR,LSUP,
     +                 MILFOR(7,II),I1,NARL,IA)
         END IF
C     ------   DIRAC   ------
      ELSE IF (ITRAIT.EQ.3 .AND. (NPROV.EQ.4 .OR. NPROV.EQ.6)) THEN
         LONG = LTAR
         IF (NTYPE.EQ.5) THEN
            NTYTA = IINFO('REEL2')
            CALL TYPMOT(NTYTA,NBREMO)
            LONG = LTAR / NBREMO
         ENDIF
         CALL SPUTTH('DIRAC',NDSDE,X(NARL,1),X(NARL,2),X(NARL,3),
     +               LONG,TAR)
      END IF
C    ------   FIN OU AUTRE ( S.P. UTILISATEUR )   ------
      DO 14 LV = 1,LSUP
         NOPT(LV) = MILFOR(4,II)
 14   CONTINUE
      END
