      SUBROUTINE MA23QU(COORBI,COORSU,NNO2,NOP52,NOP53,NUCOU,NOP43,NP3,
     +           D,DMIN,DMAX,EPS,LNOP5E,NONO2,NONO3,IPNPO,IPNPN,NOEDEP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : S/P MA23EL : DEGENERER UN QUADRANGLE 
C ---   ATTENTION : LA SOLUTION N'EST PAS TOUJOURS POSSIBLE !!!!
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE :
C     COORBI : COORDONNEES DE LA BASE INFERIEURE
C     COORSU : COORDONNEES DE LA BASE SUPERIEURE
C     NNO2   : NOMBRE DE POINTS DE LA BASE INFERIEURE
C     NOP52  : DESCRIPTIF DE LA COUCHE DE REFERENCE FORMAT NOP5
C     NUCOU  : NUMERO DE LA COUCHE EN COURS
C     NOP43  : TABLEAU NOP4 DU MAILLAGE TRIDIM EN COURS DE CONSTRUCTION
C     NP3    : NOMBRE DE POINTS ACTUELS DU MAILLAGE TRIDIM
C     NONO2  : NUMERO DES NOEUDS DE LA BASE DE REFERENCE
C     NONO3  : NUMERO DES NOEUDS DE LA BASE INFERIEURE
C     IPNPO  : POINTEUR : CORRESPODANCE BASE DE REFERENCE, BASE INF
C     IPNPN  : POINTEUR : CORRESPODANCE BASE DE REFERENCE, BASE SUP
C     D      : TABLEAU DES LONGUEURS DES ARETES ASCENDANTES
C     DMIN   : MIN DU TABLEAU D
C     DMAX   : MAX DU TABLEAU D
C     EPS    : LIMITE DE DEGENERESCENCE SOUHAITE
C SORTIE:
C     NOP53  : DESCRIPTIF FORMAT NOP5 DE L'ELEMENT CONSTRUIT
C     LNOP5E : LONGUEUR DE CE TABLEAU
C     NOP43  : TABLEAU DES COORDONNES AUGMENTE DES NOUVEAUX POINTS
C     NP3    : NOMBRE DE POINTS DU MAILLAGE MIS A JOUR
C     NOEDEP : QUAND EFFECTIVEMENT DEGENERE FAIT CORRESPONDRE LE
C              SOMMET NUMERO 1 DU PENTAEDRE AVEC LE QUADRANGLE DE BASE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     A.GOLGOLAB  INRIA JUILLET 1988
C ......................................................................
C
      REAL COORBI(3,*),COORSU(3,*),NOP43(3,*),D(*)
      INTEGER NOP52(*),NOP53(*),NONO2(*),IPNPO(*),IPNPN(*),NUDEGE(10),
     +        NUNORM(10),NONO3(*),NTRI(3,2),NONO(20),N(2),NUOBLI(10)
      LOGICAL DEGEN(10) 
  100 FORMAT(/' %% ERREUR MA23QU : QUADRANGLE MAL POSITIONNE PAR '/
     +        'RAPPORT A LA TRANSFORMATION : TILT ',I6)
C
C === CALCUL DU NOMBRE DE POINTS DEGENERES ===  
C     
      IMPRIM = IINFO('I')
C
      NBDEGE = 0
      NBNORM = 0
      NBOBLI = 0
      DO 1 I = 1 , NNO2
         J = IPNPO(NONO2(I))
         K = IPNPN(NONO2(I))
         IF ( (D(I)/DMAX.LT.EPS .AND. K.EQ.0) .OR. J.EQ.K )  THEN
C           === POINT DEGENERE
            NBDEGE = NBDEGE + 1
            NUDEGE(NBDEGE) = I
            DEGEN(I) = .TRUE.
            IF ( J .EQ. K ) THEN
               NBOBLI = NBOBLI + 1
               NUOBLI(NBOBLI) = I
            ENDIF
         ELSE
C           === POINT NORMAL
            NBNORM = NBNORM + 1
            NUNORM(NBNORM) = I
            DEGEN(I) = .FALSE.
         ENDIF
    1 CONTINUE
C
      IF ( NBDEGE .EQ. 0 ) THEN
C        === NON DEGENERE APRES REFELEXION !
C        *** PROVISOIRE ***
         NOP53(1) = 7
         NOP53(2) = 0
C                 = PROVISOIRE
         NOP53(3) = 1
C                 = PROVISOIRE
         NOP53(4) = 8
C        === BASE INFERIEURE ===
         DO 7 I = 1 , 4
            NOP53(4+I) = NONO3(I)
    7    CONTINUE
         LNOP5E = 8
C        === BASE SUPERIEURE ===
         DO 8 I = 1 , 4
            IF ( IPNPN(NONO2(I)) .EQ. 0 ) THEN
C              === ON AJOUTE LE POINT A NOP4
               NP3 = NP3 + 1
               IPNPN(NONO2(I)) = NP3
               NOP53(LNOP5E+I) = NP3
               DO 9 J = 1 , 3
                  NOP43(J,NP3) = COORSU(J,I)
    9          CONTINUE
            ELSE
               NOP53(LNOP5E+I) = IPNPN(NONO2(I))
            ENDIF
    8    CONTINUE
         LNOP5E = LNOP5E + 4
C
C
      ELSE IF ( NBDEGE .EQ. 1 ) THEN
C        === UN SEUL POINT DEGENERE ===
C        *** PROVISOIRE *** 
         WRITE (IMPRIM,100) NBDEGE
         CALL TILT
C
      ELSE IF ( NBDEGE .EQ. 2 ) THEN
C        === DEUX POINTS DEGENERES : ILS DOIVENT SE SUIVRE ===
C        *** PROVISOIRE ***
         I = NUDEGE(1)
         J = NUDEGE(2)
         KS = I + 1
         IF ( KS .NE. J ) THEN
            KS = I - 1
            IF ( KS .EQ. 0 ) KS = NNO2
            IF ( KS .NE. J ) THEN
               WRITE (IMPRIM,100) NBDEGE
               CALL TILT
            ENDIF
         ENDIF
C        === CA VA ON LE DEGENERE ===
         NNO3 = NNO2
         DO 5 I = 1 , NNO2
            IF ( .NOT. DEGEN(I) ) THEN
               NNO3 = NNO3 + 1
               IF ( IPNPN(NONO2(I)) .EQ. 0 ) THEN
C                 === ON AJOUTE LE POINT A NOP4
                  NP3 = NP3 + 1
                  IPNPN(NONO2(I)) = NP3
                  DO 6 J = 1 , 3
                     NOP43(J,NP3) = COORSU(J,I)
    6             CONTINUE
               ENDIF
               NONO3(NNO3) = IPNPN(NONO2(I))
            ELSE
               IPNPN(NONO2(I)) = IPNPO(NONO2(I))
            ENDIF
    5    CONTINUE
C
C        === ON A TOUS LES POINTS DU PENTAEDRE --> RANGEMENT ===
         IPOS = 0
         N(1) = NONO3(NUNORM(1))
         N(2) = NONO3(NUNORM(2))
         CALL MEMSUI(N,NONO3,2,4,IPOS)
         IF ( IPOS .EQ. 0 ) THEN
            CALL SWAPI(NUNORM(1),NUNORM(2))
            CALL SWAPI(NONO3(5),NONO3(6))
         ENDIF
         NOEDEP = NUNORM(1)
C               = NUMERO DE DEPART DES NOEUDS NECESSAIRE POUR MA23RF
         NONO(1) = NONO3(NUNORM(1))
         NONO(4) = NONO3(NUNORM(2))
         NONO(3) = NONO3(5)
         NONO(6) = NONO3(6)
         N(1) = NONO(1)
         N(2) = NONO3(NUDEGE(1))
         IPOS = -1
         CALL MEMSUI(N,NONO3,2,4,IPOS)
         IF (IPOS .EQ. 0 ) THEN
            NONO(2) = NONO3(NUDEGE(2))
            NONO(5) = NONO3(NUDEGE(1))
         ELSE
            NONO(2) = NONO3(NUDEGE(1))
            NONO(5) = NONO3(NUDEGE(2))
         ENDIF
C
C         IPOS = 0
C         CALL MEMSUI(NONO,NONO3,2,4,IPOS)
C         IF ( IPOS .EQ. 0 ) THEN
C            CALL SWAPI(NONO(1),NONO(2))
C            CALL SWAPI(NONO(4),NONO(5))
C         ENDIF
C        === CONSTRUCTION DE NOP5 ===
         NOP53(1) = 6
         NOP53(2) = 0
C                 = PROVISOIRE
         NOP53(3) = 1
C                 = PROVISOIRE
         NOP53(4) = 6
C        === BASE INFERIEURE ===
         LNOP5E = 4
         DO 2 I = 1 , 6
               NOP53(LNOP5E+I) = NONO(I)
    2    CONTINUE
         LNOP5E = LNOP5E + 6
C
      ELSE IF ( NBDEGE .EQ. 4 ) THEN
C        === ON NE CONSTRUIT PAS L'ELEMENT ===
         LNOP5E = 0
         RETURN
      ELSE
C        === NON PROGRAMME ===
         WRITE (IMPRIM,100) NBDEGE
         CALL TILT
      ENDIF
      END
