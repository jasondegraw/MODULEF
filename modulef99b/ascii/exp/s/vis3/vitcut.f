      SUBROUTINE VITCUT(GEO5,GEO6,SOL,PA,NBA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DE LA COUPE POUR LES VITESSES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      SOL    : TABLEAU DES SOLUTIONS AUX NOEUDS
C      PA : EQUATION DU PLAN
C      NBA : NOMBRE D'ARETES
C      PA(1:4): EQUATION DU PLAN DE COUPE :
C                                A*X + B*Y + C*Z + D = 0
C =====================================================================
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA SEPT-1987
C =====================================================================
C
      DIMENSION PA(0:4),SOL(3,*),GEO6(3,*)
      INTEGER GEO5(3,*)
      REAL LAMBDA
C
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
C
C ---- DETERMINATION DU RAPPORT DE MULTIPLICATION
      NUMFEN = 0
      NUMASQ = 0
      CALL TRFENE(XFIN,XFAX,YFIN,YFAX,NUMFEN)
      CALL TRMSQ3(XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX,NUMASQ)
      SCALE = ( XFAX-XFIN ) / ( XMAX-XMIN )
      FREEL = SCALE * VALMAX
      RAP = FLECHE / FREEL
      A = PA(1)
      B = PA(2)
      C = PA(3)
      D = PA(4)
      EPS = 1.E-4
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
         E = A*(P2-P1) + B*(Q2-Q1) + C*(R2-R1)
         F = -( D + A*P1 + B*Q1 + C*R1 )
C        --- DIFFERRENTS CAS POSSIBLES
         IF ( ABS(E) .GT. EPS ) THEN
C           --- LA DROITE COUPE LE PLAN
            LAMBDA = F/E
            IF ( LAMBDA.GE.0 .AND. LAMBDA.LE.1 ) THEN
C              --- L'ARETE COUPE LE PLAN
C              --- COORDONNEES DE L'INTERSECTION
               X = P1 + LAMBDA*(P2-P1)
               Y = Q1 + LAMBDA*(Q2-Q1)
               Z = R1 + LAMBDA*(R2-R1)
               U = (SOL(1,NS1)+LAMBDA*(SOL(1,NS2)-SOL(1,NS1)))*RAP
               V = (SOL(2,NS1)+LAMBDA*(SOL(2,NS2)-SOL(2,NS1)))*RAP
               W = (SOL(3,NS1)+LAMBDA*(SOL(3,NS2)-SOL(3,NS1)))*RAP
C
               CALL FLECH3(X,Y,Z,U,V,W,IFLEC)
            ENDIF
         ENDIF
    1 CONTINUE
      END
