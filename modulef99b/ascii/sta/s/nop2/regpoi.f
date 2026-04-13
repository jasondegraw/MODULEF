      SUBROUTINE REGPOI(NSIMP,CENTRE,RAYON,LISTE,NB,POINT,POIDS,
     +                  P,ITMAX,CRIMAX,IRET)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : OPTIMISE LA POSITION DU POINT P POUR MINIMISER LE
C     ---   MAXIMUM DES CRITERES DES TRIANGLES DE LA BOULE AUTOUR DE
C     P ( P POINT INTERNE EVIDEMMENT )
C     LISTE  : LES NB ELEMENTS DE LA BOULE
C     ITMAX  : MAXIMUM D'ITERATIONS
C     CRIMAX : SEUIL DE DECLENCHEMENT
C     IRET   : 0 ( RIEN ) , 1 ON A AVANCE
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. G. INRIA 1988
C     ...............................................................
      INTEGER    P,NSIMP(3,*),LISTE(*)
      DIMENSION  POINT(2,*),POIDS(*),CENTRE(2,*),RAYON(*)
      PARAMETER ( NBMAX = 1024 )
      INTEGER TB(NBMAX),SA(3,NBMAX)
      INTEGER S2(2)
      REAL CRIT(NBMAX),POPT(2,NBMAX)
      REAL Q(2),GS(2),V1(2),VN(2),PINIT(2),NEWP(2),PP(2),PPD(2)
C
      IRET   = 0
      NBITER = 0
      IF ( NB .EQ. 0 ) RETURN
C     -----------------------------------------------------------------
C     ------      LA BOULE CONTENANT P                           ------
C     -----------------------------------------------------------------
      DO 1 I=1,NB
         DO 1 J=1,3
            SA(J,I) = NSIMP(J,LISTE(I))
    1 CONTINUE
C     ------      LE CRITERE A BATTRE       ------
      CRINIT = -1.
C
      Q(1) = 0.
      Q(2) = 0.
      DENO = 0.
      ALPHA = SQRT(3.)/2.
C
      DO 10 I=1,NB
         INDIC = 0
         SENS = 1
         DO 2 J=1,3
            IF ( SA(J,I) .NE. P ) THEN
               INDIC = INDIC + 1
               S2(INDIC) = SA(J,I)
            ELSE
               IF ( J .EQ. 2 ) SENS = -1
            END IF
    2    CONTINUE
C
         GS(1) = 0.
         GS(2) = 0.
         DO 3 J=1,2
            DO 3 K=1,2
               GS(K) = GS(K) + POINT(K,S2(J))
    3    CONTINUE
C        ---   BARYCENTRE FACE EXTERNE I :
         GS(1) = GS(1) / 2.
         GS(2) = GS(2) / 2.
C        ---   NORMALE INTERNE FACE I :
         DO 4 K=1,2
            V1(K) = POINT(K,S2(2)) - POINT(K,S2(1))
    4    CONTINUE
         VN(1) =  - SENS * V1(2)
         VN(2) =    SENS * V1(1)
C         DD = VN(1)*VN(1) + VN(2)*VN(2)
C         DD = SQRT(DD)
C        ---   POINT OPTIMAL POUR LA FACE I :
         DO 5 K=1,2
            POPT(K,I) = GS(K) + VN(K) * ALPHA
    5    CONTINUE
         CALL MESELE(POINT,SA(1,I),1,CRIT(I),SURFAC,JRET)
         IF ( CRIT(I) .LE. 0. ) THEN
             CALL TILT  
         ELSE
             CRIT(I) = 1. / CRIT(I)
         END IF
C        ---   CRITERE A BATTRE   ---
         CRINIT = MAX(CRINIT,CRIT(I))
         DO 6 K=1,2
            Q(K) = Q(K) + POPT(K,I) * CRIT(I)
    6    CONTINUE
         DENO = DENO + CRIT(I)
   10 CONTINUE
      CRITP    = CRINIT
      IF ( CRINIT .LT. CRIMAX ) GO TO 30
C     ---   OPTIMUM :
      Q(1) = Q(1) / DENO
      Q(2) = Q(2) / DENO
C     ------------------------------------------------------------------
C     PROCESSUS ITERATIF
C     ------------------------------------------------------------------
      PINIT(1) = POINT(1,P)
      PINIT(2) = POINT(2,P)
C
      DO 11 K=1,2
         NEWP(K) = POINT(K,P)
   11 CONTINUE
      COEF = .1
      EPS  = 1.E-05
C
      DMIN = 0.01 * COEF * SQRT(   (Q(1)-NEWP(1)) * (Q(1)-NEWP(1))
     +                           + (Q(2)-NEWP(2)) * (Q(2)-NEWP(2))  )
   20 CONTINUE
      NBITER = NBITER + 1
      DO 12 K=1,2
         PP(K)  = POINT(K,P)
         PPD(K) = PP(K) + ( Q(K) - PP(K) ) * COEF
         POINT(K,P) = PPD(K)
         Q(K) = 0.
   12 CONTINUE
      DENO = 0.
      CRITC = 0.
      CRITM = 1.
      DO 14 I=1,NB
         CALL MESELE(POINT,SA(1,I),1,CRIT(I),SURFAC,JRET) 
         CRIT(I) = 1. / CRIT(I)
         CRITC = MAX( CRITC,CRIT(I) )
         CRITM = MIN( CRITM,CRIT(I) )
         DO 13 K=1,2
            Q(K) = Q(K) + POPT(K,I) * CRIT(I)
   13    CONTINUE
         DENO = DENO + CRIT(I)
   14 CONTINUE
      Q(1) = Q(1) / DENO
      Q(2) = Q(2) / DENO
      DD = COEF * SQRT(  (Q(1)-PP(1)) * (Q(1)-PP(1))
     +                 + (Q(2)-PP(2)) * (Q(2)-PP(2)) )
      IF ( CRITC .LE. CRITP .AND. CRITM .GT. 0. ) THEN
C        ---   ON A PROGRESSE :
          IRET  = 1
          COEF  = 3. * COEF
          CRITP = CRITC
          NEWP(1) = PPD(1)
          NEWP(2) = PPD(2)
      ELSE
C        ---  PERDU :
          COEF = COEF / 2.
          POINT(1,P) = PP(1)
          POINT(2,P) = PP(2)
      END IF
C
      IF ( DD .GT. DMIN  .AND.  COEF .GT. EPS
     +                   .AND.  NBITER .LT. ITMAX ) THEN
         GO TO 20
      END IF
C
   30 CONTINUE
C     ------   MISE A JOUR DE POIDS   ------
      SDIST    = 0.
      POIDS(P) = 0.
      DO 17 I=1,NB
         II = LISTE(I)
         CALL BOUL2(POINT,NSIMP(1,II),CENTRE(1,II),RAYON(II))
         DO 16 J=1,3
            IS = NSIMP(J,II)
            IF ( IS .NE. P ) THEN
               DIST = 0.
               DO 15 K=1,2
                  DIST = DIST + ( POINT(K,P) - POINT(K,IS) ) ** 2
   15          CONTINUE
               DIST = SQRT( DIST )
               SDIST = SDIST + 1. / DIST
               POIDS(P) = POIDS(P) + POIDS(IS) / DIST
            END IF
   16    CONTINUE
   17 CONTINUE
      POIDS(P) = POIDS(P) / SDIST
C
      END
