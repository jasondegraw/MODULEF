      SUBROUTINE CUTCAR(GEO5,GEO6,SOL,PA,NBAP1,NCUT,NAC,LLSARC,CUTLST)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTITUER UNE LISTE DES POINTS D'INTERSECTION DU PLAN DE
C        COUPE AVEC LES ARETES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      SOL    : TABLEAU DES SOLUTIONS AUX NOEUDS
C      PA(1:4): EQUATION DU PLAN DE COUPE :
C                                A*X + B*Y + C*Z + D = 0
C      NBAP1  : NOMBRE D'ARETES + 1
C      NCUT   : NATURE DE LA COUPE
C               = 4 --> COUPE POUR ISOVALEUR
C               = 3 --> COUPE POUR LE MAILLAGE
C  SORTIE :
C  ------
C      LLSARC(I) : = 0 SI L'ARETE I N'EST PAS COUPE
C                  = NUMERO DU DEUXIEME INDICE DE CUTLST OU
C                    L'INTERSECTION EST STOCKEE
C                  < 0 SI ARETE COUPEE PRES DE L'EXTREMITE
C
C      CUTLST( 1:3 , I ) : COORDONNEES DE L'INTERSECTION DU PLAN DE
C                          COUPE AVEC L'ARETE
C      CUTLST( 4 , I )   : SOLUTION AU POINT D'INTERSECTION
C
C      NAC  : NOMBRE D'ARETES COUPEES
C =====================================================================
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA SEPT-1987
C =====================================================================
C
      PARAMETER ( EPS = 0.001 )
      DIMENSION  LLSARC(NBAP1),CUTLST(NCUT,NBAP1),PA(0:4),SOL(*),
     +GEO6(3,*)
      INTEGER GEO5(3,*)
      DOUBLE PRECISION  LAMBDA,F,E
C
      NBA = NBAP1 - 1
      A = PA(1)
      B = PA(2)
      C = PA(3)
      D = PA(4)
      NAC = 0
      EPSS = 1.-EPS
C ===== BOUCLE SUR LES ARETES ==========
      DO 1 I = 1 ,NBA
C        --- NUMEROS DES SOMMETS
         NS1 = ABS(GEO5(1,I))
         NS2 = ABS(GEO5(2,I))
C        --- COORDONNEES DES SOMMETS DE L'ARETE
         P1 = GEO6(1,NS1)
         Q1 = GEO6(2,NS1)
         R1 = GEO6(3,NS1)
         P2 = GEO6(1,NS2)
         Q2 = GEO6(2,NS2)
         R2 = GEO6(3,NS2)
C        --- EQUATION DE L'INTERSECTION DROITE-PLAN ( LAMBDA*E = F )
         E = DBLE(A)*(DBLE(P2)-DBLE(P1)) + DBLE(B)*(DBLE(Q2)-DBLE(Q1))
     +     + DBLE(C)*(DBLE(R2)-DBLE(R1))
         F = -( DBLE(D) + DBLE(A)*DBLE(P1) + DBLE(B)*DBLE(Q1) +
     +       DBLE(C)*DBLE(R1) )
C        --- DIFFERRENTS CAS POSSIBLES
         IF ( DABS(E) .LT. DBLE(EPS) ) THEN
C           --- DROITE PARALLELE OU CONFONDUE AVEC LE PLAN
C           --- ON LA CONSIDERE COMME NON COUPEE PAR LE PLAN
            LLSARC(I) = 0
         ELSE
C           --- LA DROITE COUPE LE PLAN
            LAMBDA = F/E
            IF ( LAMBDA.GT.-1.E-7 .AND. LAMBDA.LT.1+1.E-7 ) THEN
C            IF ( LAMBDA.GT.0.D0 .AND. LAMBDA.LT.1.D0 ) THEN
C              --- L'ARETE COUPE LE PLAN
               NAC = NAC+1
               LLSARC(I) = NAC
C              --- COORDONNEES DE L'INTERSECTION
               CUTLST(1,NAC) = P1 + LAMBDA*(P2-P1)
               CUTLST(2,NAC) = Q1 + LAMBDA*(Q2-Q1)
               CUTLST(3,NAC) = R1 + LAMBDA*(R2-R1)
               IF ( NCUT .EQ. 4 ) CUTLST(4,NAC) = SOL(NS1) +
     +                            LAMBDA*(SOL(NS2)-SOL(NS1))
C              --- CODAGE ET CONTROLE DES POINTS LIMITES
               IF ( LAMBDA.LT.EPS .OR. LAMBDA.GT.EPSS ) THEN
                  LLSARC(I) = -LLSARC(I)
C                 --- ON VERIFIE SI LE POINT N'EXISTE PAS DEJA
                  X = CUTLST(1,NAC)
                  Y = CUTLST(2,NAC)
                  Z = CUTLST(3,NAC)
                  DO 2 J = 1 , I-1
                     IF ( LLSARC(J) .LT. 0 ) THEN
                        N = ABS(LLSARC(J))
                        IF ( ABS(CUTLST(1,N) - X) .LT. EPS ) THEN
                           IF ( ABS(CUTLST(2,N) - Y) .LT. EPS ) THEN
                              IF ( ABS(CUTLST(3,N) - Z) .LT. EPS ) THEN
C                                --- C'EST LE MEME POINT
                                 NAC = NAC - 1
                                 LLSARC(I) = LLSARC(J)
                                 GOTO 1
                              ENDIF
                           ENDIF
                        ENDIF
                     ENDIF
    2             CONTINUE
               ENDIF
            ELSE
C              --- L'ARETE NE COUPE PAS LE PLAN
               LLSARC(I) = 0
            ENDIF
         ENDIF
    1 CONTINUE
      LLSARC(NBA+1) = NAC+1
      END
