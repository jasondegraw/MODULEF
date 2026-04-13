      SUBROUTINE COSNOB(M,XM,NFNOPO,NINOPO,NVEC,U0,U1,DU0,DU1,ND,
     +                  NFB,NIB,NTAB,FONINT,VALCLR,VALCLD)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  UTILITAIRE COSNOB : CREER UNE SD B A PARTIR DE NOPO ET D'UNE FONCTION
C  ----------------   ( MEME BUT QUE COSDB )
C  U(I) ( V(I) ) = FONCTION(X(I),Y(I),Z(I)) AU POINT I DE LA SD NOPO
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CETTE STRUCTURE SERA EXPLOITEE LORS DE LA RESOLUTION DE PROBLEME :
C       -  EVOLUTIF . ( SIMPLE PRECISION )
C             NVEC = 1  ELLE CONTIENT LA VALEUR INITIALE
C             NVEC = 2  ELLE CONTIENT LES 2 VALEURS INITIALES
C             VOIR NOTICE SPECIALISEE ET NOTICE PB EVOLUTIFS
C       - EN ELASTICITE . ( DOUBLE PRECISION )
C       - AILLEURS . NVEC QUELCONQUE
C  PARAMETRES :
C  ----------
C  M             : SUPER TABLEAU
C  NFNOPO,NINOPO : NOPO D'ENTREE
C  NVEC          : NOMBRE DE VECTEURS (1 OU 2 OU ..)
C                  SI NVEC > 0  SIMPLE PRECISION, NVEC < 0 DOUBLE P.
C  U , DU         : VECTEURS DIMENSIONNES REMPLIS ICI
C  ND            : NBRE DE DL PAR NOEUD (S'IL EST CONSTANT), 0 SINON
C  NFB,NIB       : NUMERO ET NIVEAU DU FICHIER RESULTAT B
C                  SI NFB = 0  NVEC = 1 EST OBLIGATOIRE
C  NTAB          : NOMBRE DE TABLEAUX ASSOCIES A LA S.D. B
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR   : P.L. GEORGE INRIA OCTOBRE 1980
C .....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),U0(*),U1(*),NZB(16),NZNOPO(19),COO4(3)
      DOUBLE PRECISION DU0(*),DU1(*),VALCLD
      COMMON/TRAVA1/NTITR(20),NDAT(2),NOMCR(6),LONREE,IMPR,IFIL(3)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NEB,NZB(1)),(NENOPO,NZNOPO(1))
      LOGICAL FONINT
      EXTERNAL VALCLR,VALCLD
  100 FORMAT(1X,78('&')/' MODULE COSNOB : ',20A4/1X,78('&')/)
  200 FORMAT(1X,78('&')/' FIN DU MODULE COSNOB '/1X,78('&')/)
  300 FORMAT(' %% ERREUR COSNOB : NFB = 0 ET NVEC > 1 . IMPOSSIBLE')
  400 FORMAT(' ** WARNING COSNOB : FAIRE A LA MAIN LES ',I6,
     +       ' ECRITURES SUR LE FICHIER ',I6)
  500 FORMAT(' %% ERREUR COSNOB : NCOPNP = 0 , CAS NON TRAITABLE '/
     +       ' UTILISER LE MODULE COSMCB')
      IF ( IMPR .NE. 0 ) WRITE (IMPRIM,100) NTITR
C     -----  RESTITUTION DE LA SD NOPO   -----
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,NCNOPO,ICNOPO)
      NDIM = M( IANOP2)
      NP   = M( IANOP2 + 21 )
      NCOPNP = M( IANOP2 + 3 )
      IF ( NCOPNP .EQ. 0 ) THEN
         WRITE (IMPRIM,500)
         STOP
      END IF
      LUVS = ND * NP
C     -----  TABLEAUX B0 ET B1   -----
      CALL INICSD(M,'B   ',NIB,NZB,16,NCBS,ICBS)
      NOMSD = ICHAR4('B   ')
      LB0   = MAX(LB0,32)
      CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
      CALL INTAB0(CHAR4(NOMSD),NIB,NTAB,M(IAB0))
C     -----  TABLEAUX B2 B3 B4  -----
      LB2  = 11
      LB3  =  2
      LB4  = LUVS
      CALL READRE(1,CHAR4(NB2),IAB2,LB2,M,I)
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
      NTYB  = 2
      IF ( NVEC . LT. 0 ) NTYB = 5
      LB4 = LB4 * ( NTYB / 2 )
      CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,I)
C
      M(IAB2)   = NTYB
      M(IAB2+1) = 2
      NDSM = 1
      M(IAB2+2) = NDSM
      M(IAB2+3) = LUVS
      M(IAB2+4) = 1
      M(IAB2+5) = 1
      M(IAB2+6) = NP
      M(IAB2+7) = IABS(NVEC)
      M(IAB2+8) = ND
      M(IAB2+9) = LUVS
      M(IAB2+10)=-1
C
      M(IAB3)   = 0
      M(IAB3+1) = LUVS
C
      NOPFI = 0
      CALL SDSAUV(M,'B   ',NFB,NIB,NZB,16,NCBS,ICBS,NOPFI)
C     ----------------------------------------------
C     ------   CALCUL DE U OU DU POUR LE VECTEUR 1 :
C     ----------------------------------------------
      IF ( NTYB .EQ. 2 ) THEN
         IND = 1
         DO 10 I=1,NP
            COO4(3) = 0.
            DO 11 J=1,NDIM
               COO4(J) = XM( IANOP4 + NDIM*(I-1) + J - 1 )
   11       CONTINUE
            X = COO4(1)
            Y = COO4(2)
            Z = COO4(3)
            DO 12 K=1,ND
               IF ( FONINT ) THEN
                   U0(IND) = VALCL1(M,K,X,Y,Z)
               ELSE
                   U0(IND) = VALCLR(K,X,Y,Z)
               END IF
               IND = IND + 1
   12       CONTINUE
   10    CONTINUE
         IF ( NFB .GT. 0 ) WRITE (NFB) LB4,(U0(I),I=1,LB4)
         CALL TRTATA(U0,M(IAB4),LB4)
      ELSE
         IND = 1
         DO 20 I=1,NP
            COO4(3) = 0.
            DO 21 J=1,NDIM
               COO4(J) = XM( IANOP4 + NDIM*(I-1) + J - 1 )
   21       CONTINUE
            X = COO4(1)
            Y = COO4(2)
            Z = COO4(3)
            DO 22 K=1,ND
               IF ( FONINT ) THEN
                   DU0(IND) = VALCL1(M,K,X,Y,Z)
               ELSE
                   DU0(IND) = VALCLD(K,X,Y,Z)
               END IF
               IND = IND + 1
   22       CONTINUE
   20    CONTINUE
         IF ( NFB .GT. 0 ) WRITE (NFB) LB4,(DU0(I),I=1,LB4/2)
         CALL TRTATA(DU0,M(IAB4),LB4)
      END IF
      IF ( IABS(NVEC) .EQ. 1) GO TO 2
C     ----------------------------------------------
C     ------   CALCUL DE U OU DU POUR LE VECTEUR 2 :
C     WARNING : INDICE DU D.L. DECALE DE ND !!!!!!!!
C     POUR DIFFERENCIER LES VECTEURS 1 ET 2 !!!!!!!!
C     ----------------------------------------------
      IF ( NTYB .EQ. 2 ) THEN
         IND = 1
         DO 30 I=1,NP
            COO4(3) = 0.
            DO 31 J=1,NDIM
               COO4(J) = XM( IANOP4 + NDIM*(I-1) + J - 1 )
   31       CONTINUE
            X = COO4(1)
            Y = COO4(2)
            Z = COO4(3)
            DO 32 K=1,ND
               KK = K + ND
               IF ( FONINT ) THEN
                   U1(IND) = VALCL1(M,KK,X,Y,Z)
               ELSE
                   U1(IND) = VALCLR(KK,X,Y,Z)
               END IF
               IND = IND + 1
   32       CONTINUE
   30    CONTINUE
         IF ( NFB .GT. 0 ) THEN
            WRITE (NFB) LB4,(U1(I),I=1,LB4)
         ELSE
            WRITE (IMPRIM,300)
            STOP
         END IF
      ELSE
         IND = 1
         DO 40 I=1,NP
            COO4(3) = 0.
            DO 41 J=1,NDIM
               COO4(J) = XM( IANOP4 + NDIM*(I-1) + J - 1 )
   41       CONTINUE
            X = COO4(1)
            Y = COO4(2)
            Z = COO4(3)
            DO 42 K=1,ND
               KK = K + ND
               IF ( FONINT ) THEN
                   DU1(IND) = VALCL1(M,KK,X,Y,Z)
               ELSE
                   DU1(IND) = VALCLD(KK,X,Y,Z)
               END IF
               IND = IND + 1
   42       CONTINUE
   40    CONTINUE
         IF ( NFB .GT. 0 ) THEN
            WRITE (NFB) LB4,(DU1(I),I=1,LB4/2)
         ELSE
            WRITE (IMPRIM,300)
            STOP
         END IF
      END IF
      IF ( IABS(NVEC) .GT. 2 ) THEN
         WRITE (IMPRIM,400) IABS(NVEC)-2,NFB
      END IF
    2 CONTINUE
      IF ( IMPR .NE. 0 ) WRITE (IMPRIM,200)
      END
