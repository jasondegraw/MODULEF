      SUBROUTINE TM3L2C(NDSDE,NBPOLY,NPI,POLY,VOLUM,NOTELM,DMASSE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE MASSE DES ELEMENTS TRIDIMENSIONNELS
C  ---   LAGRANGE DE DEGRE 2 ISOPARAMETRIQUES
C  PARAMETRES D''ENTREE :
C  --------------------
C  NBPOLY : NBRE DE POLYNOMES
C  NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C  POLY   : VALEUR DES POLYNOMES DE BASE LAGRANGE SUR L ELEMENT
C          UNITE AUX POINTS D'INTEGRATION
C          POLY(I,  L)  = P(I) (XL)  I=1,...,NBPOLY  J=1,...,NPI
C  PARAMETRE RESULTAT :
C  --------------------
C  DMASSE : MATRICE DE MASSE STOCKEE   1 2 4 .
C                                        3 5 .
C                                          6 .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C  .....................................................................
      DOUBLE PRECISION BL,POIDEL,S,POLY(NBPOLY,NPI)
      DIMENSION VOLUM(*),DMASSE(*),NOTELM(*)
      COMMON /THELA0/  INDIC(10),BL(3,27),POIDEL(27),
     +                 S,RO(27),X,Y,Z,L,J,I,N,NTHE(762)
C
       IF ( ABS(NOTELM(1)) .LT. 20 ) GO TO 5
          DO 2 L = 1,NPI
             N = NDSDE
             X = BL(1,L)
             Y = BL(2,L)
             Z = BL(3,L)
             I = 1
             CALL SPUTTH('CAPA',N,X,Y,Z,I,RO(L))
    2     CONTINUE
      GOTO 15
C
    5    DO 10 L = 1,NPI
            RO(L) = VOLUM(1)
   10    CONTINUE
C     --  CALCUL DE LA MATRICE DE MASSE (I.E. CAPACITE)
   15 N = 0
      DO 40 J=1,NBPOLY
         DO 30 I=1,J
            S = 0.D0
            DO 20 L=1,NPI
               S = S + POIDEL(L) * RO(L) * POLY(J,L) * POLY(I,L)
   20       CONTINUE
            N = N + 1
            DMASSE(N) = S
   30    CONTINUE
   40 CONTINUE
      END
