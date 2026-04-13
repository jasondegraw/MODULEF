      SUBROUTINE  REMPLI(M,IADR,TAR,LTAR,NDSDE,NPROV,NOPT,X,NDIM,NPO,
     +                   I1,NARL,IA,NBGROU,NTYPE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  REMPLIR LES TABLEAUX DES CONSTANTES DU MATERIAU A PARTIR DES
C  ----   S.D  MILI ET FORC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IADR  : ADRESSE DU TABLEAU CONCERNE
C     TAR   : TABLEAU A REMPLIR
C     LTAR  : NOMBRE DE MOTS DU TABLEAU TAR
C     NDSDE : NUMERO DE SOUS-DOMAINE OU DE REFERENCE
C     NPROV : 1      MILI   CLASSIQUE
C             2      FORC   CLASSIQUE
C             3 THER MILI + DIRAC
C             4 THER FORC + DIRAC
C             5 ELAS MILI + DIRAC
C             6 ELAS FORC + DIRAC
C     NOPT  : TYPE DU MATERIAU  >0 ISOTROPE -   <0 ANISOTROPE
C     X     : COORDONNEES DES NPO SOMMETS DE L ELEMENT COURANT
C     I1    : ADRESSE RELATIVE DANS TAR
C     IA    : ADRESSE DANS MAIL ( CF S.D. MAIL ) DU DEBUT DE L ELEMENT
C     NARL  : NUMERO DE L ARETE ( NUMEROTATION LOCALE ) DE L ELEMENT
C     NTYPE : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : MARINA ROTTMAN  ** INRIA **  1977
C  ...................................................................
      CHARACTER*4 CHAR4
      REAL TAR
      DIMENSION  M(*),X(NPO,*),TAR(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
  200 FORMAT(' ** WARNING REMPLI : S-D OU REFERENCE ',I3,
     +       ' NON DECRIT , VALEURS MISES A 0')
  300 FORMAT(' ADRESSE : ',I5,' NOM : ',A4,' ADRESSE INITIALE : ',I5)
  100 FORMAT(' %% ERREUR REMPLI : LE TABLEAU ',A4,' N EST PAS TROUVE')
  101 FORMAT(' %% ERREUR REMPLI : ADRESSE DANS MILI / FORC : ',I6)
      IF( LTAR .EQ. 0 ) RETURN
      IMPR1 = IABS(IMPRE)
      N1  = 7
      N2  = 5
      IF ( NBGROU .LT. 0 ) NBGROU = - NBGROU
      DO 2 I=1,NBGROU
         II   = I
         NOSD = M(IADR+N1*(I-1))
         IF ( NDSDE .EQ. NOSD ) GO TO 1
    2 CONTINUE
      IF( IMPR1 .GE. 8 ) WRITE (IMPRIM,200) NDSDE
      RETURN
    1 CONTINUE
C
C DANS LE TABLEAU V IL Y A DES RENSEIGNEMENTS POUR MASSE
C                                                  RAIDEUR
C                              DANS CET ORDRE
C    CODE DE TRAITEMENT
C    ------------------
      IASD   = IADR+N1*(  II-1)
      ITRAIT = M(IASD+N2-1)
C     ------    UN TABLEAU   ------
      IF ( ITRAIT .EQ. 1 ) THEN
         CALL TROUVE(NYP,CHAR4(M(IASD+N2)),IAT,L,NUMC,M)
         IF ( IAT .EQ. 0 ) THEN
            WRITE (IMPRIM,100) M(IASD+N2)
            IF( IMPRE .LT. 0 ) WRITE (IMPRIM,101) IADR
            STOP
         END IF
         IF( IMPRE .LE. -3 ) WRITE (IMPRIM,300) IAT,M(IASD+N2),
     +   M(IASD+N2+1)
         IADEB = M(IASD+N2+1)+I1-1+IAT
         IMI   = 0
         IF( M(IASD+2) .NE. 0 ) IMI = IMI+(M(IASD+2)-1)*LTAR
         DO 13 I=1,LTAR
            TAR(I+IMI) = M(IADEB+I-1)
   13    CONTINUE
C     ------   UN SOUS-PROGRAMME   ------
      ELSE IF ( ITRAIT .EQ. 2 ) THEN
         IF (NPROV.EQ.1 .OR. NPROV.EQ.3 .OR. NPROV.EQ.5) THEN
            CALL MILIEU(M,M(IASD+N2),X,NDIM,NPO,TAR,LTAR,M(IASD+N2+1),
     +                  I1,NARL,IA)
         ELSE
            CALL FORCE(M,M(IASD+N2),X,NDIM,NPO,TAR,LTAR,M(IASD+N2+1),
     +                 I1,NARL,IA)
         END IF
C     ------   DIRAC   ------
      ELSE IF (ITRAIT.EQ.3 .AND. (NPROV.EQ.4 .OR. NPROV.EQ.6)) THEN
         LONG = LTAR
         IF (NTYPE.EQ.5) LONG = LTAR / 2
         CALL SPUTTH('DIRAC',NDSDE,X(NARL,1),X(NARL,2),X(NARL,3),
     +               LONG,TAR)
      END IF
C    ------   FIN OU AUTRE ( S.P. UTILISATEUR )   ------
      NOPT = M(IASD+3)
      END
