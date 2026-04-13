      SUBROUTINE RCHFR2(NVOIS,NSIMP,CENTRE,RAYON,NE,NEWNUM,W,NFRO,IER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ELIMINER LES ELEMENTS DU MAILLAGE CONVEXIFIE PAR RECONNAISANCE
C  ---   DE LA FRONTIERE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    IN :
C         NSIMP(1:3,NE)  SOMMETS DES SIMPLEXES
C         NFRO(1:2,*)    LES FACES REELLES
C         NVOIS(1:3,NE)  SIMPLEXE ADJACENT PAR LA FACE DEFINIE VIA
C                        LE POINT VOYEUR
C                        PLUS CODAGE FRONTIERE REELLE
C         NE             NOMBRE DE SIMPLEXES
C         W(1:2,*)       TABLEAU DE TRAVAIL
C         NEWNUM(NE)     TABLEAU DE TRAVAIL ET POINTEUR FACE REELLE
C    OUT : NSIMP,NVOIS,NE TASSES  (SIMPLEXES SUPPRIMES)
C         IER = 0 OK SINON ERREUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :   PL. GEORGE F.HECHT INRIA 1987
C  ...................................................................
      REAL    CENTRE(2,*),RAYON(*)
      INTEGER NSIMP(3,*),NVOIS(3,*),W(2,NE),S
      DIMENSION NUTRFA(2),NFRO(2,*),NEWNUM(*)
      INTEGER ISOMET(2)
C     INITIALISATIONS :
      IER = 0
      DO 10 I=1,NE
         W(1,I) = 0
   10 W(2,I) = 0
C     RECHERCHER UN ELEMENT INTERNE
      IEL1 = 0
      DO 4 I=1,NE
         DO 3 J=1,3
            IELV = NVOIS(J,I)
            IF ( IELV .LT. 0 ) THEN
C              UNE FACE FRONTIERE OU SON INVERSE
               IFR = NEWNUM(I)
               DO 1  K=1,2
                  NUTRFA(K) = NFRO(K,IFR)
    1    CONTINUE
               IFACE = J
               CALL SOFACE(NSIMP,I,IFACE,ISOMET)
               CALL TRIEN1(NUTRFA,2)
               CALL TRIEN1(ISOMET,2)
               ICOM = 0
               IF ( NUTRFA(1) .EQ. ISOMET(1) ) THEN
                  IF ( NUTRFA(2) .EQ. ISOMET(2) ) THEN
                        ICOM = 1
                  END IF
               END IF
               IF ( ICOM .EQ. 0 ) GO TO 3
               DO 2 K=1,2
                  NUTRFA(K) = NFRO(K,IFR)
    2    CONTINUE
               CALL SOFACE(NSIMP,I,IFACE,ISOMET)
               IF ( ISOMET(1) .EQ. NUTRFA(1) .AND.
     &              ISOMET(2) .EQ. NUTRFA(2) ) THEN
                    IEL1 = ABS(IELV)
                    IEL2 = I
                    GO TO 5
               END IF
               IEL1 = I
               IEL2 = ABS(IELV)
               GO TO 5
            END IF
    3    CONTINUE
    4 CONTINUE
    5 CONTINUE
      IF ( IEL1 .EQ. 0 ) THEN
          IER = 1
          STOP
      END IF
C     INITIALSATION DU MARQUAGE :
      INV = 0
      IELEME = IEL1
      IF ( INV .EQ. 1 ) IELEME = IEL2
      IEL = IELEME
      I = 1
      W(1,I) = IEL
      W(2,I) = 0
      NSIMP(1,IEL) = - NSIMP(1,IEL)
C     CONSTUIRE LE GRAPHE A PARTIR DE IEL
   70 CONTINUE
      IF ( I .GT. 0 ) THEN
         W(2,I) = W(2,I) + 1
         IF ( W(2,I) .LE. 3 ) THEN
            S = NVOIS(W(2,I),W(1,I))
            IF ( S .GT. 0 ) THEN
               IF ( NSIMP(1,S) .GT. 0 ) THEN
                  I      = I + 1
                  W(1,I) = S
                  W(2,I) = 0
                  NSIMP(1,S) = - NSIMP(1,S)
               ENDIF
            ENDIF
         ELSE
            I = I - 1
         ENDIF
         GOTO  70
      END IF
C     TASSER
      DO 100 I=1,NE
         IF ( NSIMP(1,I) .GT. 0 ) THEN
            NSIMP(1,I) = - NSIMP(1,I)
         ELSE
            NSIMP(1,I) = ABS ( NSIMP(1,I) )
         END IF
  100 CONTINUE
      DO 200 I=1,NE
         DO 200 K=1,3
            IELV = NVOIS(K,I)
            IF ( IELV .LT. 0 ) THEN
               NVOIS(K,I) = - IELV
            END IF
  200 CONTINUE
      END
