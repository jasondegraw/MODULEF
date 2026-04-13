      SUBROUTINE MA23SE(COORBI,COORSU,NOP52,NOP53,NUCOU,NOP43,NP3,
     +D,DMIN,DMAX,EPS,LNOP5E,NONO2,NONO3,IPNPO,IPNPN,NOEDEP)
C ======================================================================
C BUT : S/P MA23EL : DEGENERER UN SEGMENT
C ======================================================================
C ENTREE :
C     COORBI : COORDONNEES DE LA BASE INFERIEURE
C     COORSU : COORDONNEES DE LA BASE SUPERIEURE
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
C     NOEDEP : NUMERO LOCAL DU NOEUD NON DEGENERE ( 1 OU 2 )
C ======================================================================
C     A.GOLGOLAB  INRIA JUILLET 1988
C ======================================================================
C
      REAL COORBI(3,*),COORSU(3,*),NOP43(3,*),D(*)
      INTEGER NOP52(*),NOP53(*),NONO2(*),IPNPO(*),IPNPN(*),NUDEGE(10),
     +NUNORM(10),NONO3(*),NTRI(3,2),NONO(20),NUOBLI(10)
      LOGICAL DEGEN(10)
C
C === CALCUL DU NOMBRE DE POINTS DEGENERES ===
      NBDEGE = 0
      NBNORM = 0
      NBOBLI = 0
      DO 1 I = 1 , 2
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
C === DECISION ===
      IF ( NBDEGE .EQ. 0 ) THEN
C        === NON DEGENERE APRES REFELEXION !
         NOP53(1) = 4
         NOP53(2) = 0
C                 = PROVISOIRE
         NOP53(3) = 1
C                 = PROVISOIRE
         NOP53(4) = 4
C        === BASE INFERIEURE ===
         DO 7 I = 1 , 2
            NOP53(4+I) = NONO3(I)
    7    CONTINUE
         LNOP5E = 8
C        === BASE SUPERIEURE ===
         DO 8 I = 1 , 2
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
         LNOP5E = LNOP5E + 2
C
C
      ELSE IF ( NBDEGE .EQ. 2 ) THEN
C        === 2 POINTS DEGENERES ===
         LNOP5E = 0
         RETURN
C
      ELSE
C        === 1 POINT DEGENERE ===
         NNO3 = 2
         DO 5 I = 1 , 2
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
C        === ON A TOUS LES POINTS DU TRIANGLE ===
C         IPOS = 0       OPTIM
         NOEDEP = NUNORM(1)
C               = NUMERO DE DEPART DES NOEUDS NECESSAIRE POUR MA23RF
C        === CONSTRUCTION DE NOP5 ===
         NOP53(1) = 3
         NOP53(2) = 0
C                 = PROVISOIRE
         NOP53(3) = 1
C                 = PROVISOIRE
         NOP53(4) = 3
C        === BASE INFERIEURE ===
         LNOP5E = 4
         DO 2 I = 1 , 3
               NOP53(LNOP5E+I) = NONO3(I)
    2    CONTINUE
         LNOP5E = LNOP5E + 3
C
      ENDIF
      END
