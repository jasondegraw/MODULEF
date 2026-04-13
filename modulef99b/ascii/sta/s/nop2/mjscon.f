      SUBROUTINE MJSCON(COOR,POIDS,NP,NPINIT,TETE,LONGX,LONGY,LINK,
     +                   SORTIE,LIBRE)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TESTER LE POINT NP ET METTRE A JOUR L'ESPACE DE CONTROLE
C     ---
C     OUT : SORTIE
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER TETE(0:LONGX,0:LONGY)
      INTEGER LINK(*)
      REAL COOR(2,*),POIDS(*)
      INTEGER PRECIS,LIBRE,III
      PARAMETER(PRECIS=2**24-1)
      CHARACTER*6 SORTIE
C
      LONGUX = ( PRECIS + 1 ) / LONGX
      LONGUY = ( PRECIS + 1 ) / LONGY
C     ALPHA EST SQRT(2) / 2. MINORE  ET DIVISE PAR 2. POUR LE TEST
      ALPHA  = 0.690 / 2.  
C     -------------------------------
C     ---   INDICES DU POINT NP   --- 
C     -------------------------------
      INDICX = COOR(1,NP) / LONGUX
      INDICY = COOR(2,NP) / LONGUY
C     -------------------------------------------------
C     ---   PARCOURIR LES CASES VOISINE SELON POIDS --- 
C     -------------------------------------------------
      III = POIDS(NP)/ MIN(LONGUX,LONGUY)
      K = MAX( III, 1 ) 
C     
C     ------------------------------------------
C     ---  LA CASE INDICX, INDICY            --- 
C     ------------------------------------------
      I = INDICX
      J = INDICY
      IPOIN = TETE(I,J)   
 11   CONTINUE 
      IF ( IPOIN .NE. 0 ) THEN
         DIST = ( COOR(1,IPOIN) - COOR(1,NP) ) ** 2
     +        + ( COOR(2,IPOIN) - COOR(2,NP) ) ** 2
         DIST = SQRT(DIST)
         IF (  POIDS(IPOIN) .NE. 0.  .AND. 
     +      DIST .LE. ALPHA* ( POIDS(NP)+POIDS(IPOIN) ) ) THEN  
            SORTIE = 'RIEN  ' 
            RETURN
         ELSE
            IPOIN = LINK(IPOIN)
            GO TO 11
         END IF
      END IF  
C     --------------------------------
C     ---  LES CASES ENTOURANTES   --- 
C     --------------------------------
      IVOIS = 0 
      JVOIS = 0
  100 CONTINUE  
      IVISI = IVOIS
      JVISI = JVOIS
      IVOIS = IVOIS + 1 
      IF ( IVOIS .GT. K ) GO TO 200
      JVOIS = JVOIS + 1 
      I1VOIS = - IVOIS 
      I2VOIS =   IVOIS 
      IF ( I1VOIS + INDICX .LT. 0 ) THEN 
         I1VOIS = - INDICX
      END IF
      IF ( I2VOIS + INDICX .GT. LONGX ) THEN 
         I2VOIS = LONGX - INDICX
      END IF
      J1VOIS = - JVOIS 
      J2VOIS =   JVOIS 
      IF ( J1VOIS + INDICY .LT. 0 ) THEN 
         J1VOIS = - INDICY
      END IF
      IF ( J2VOIS + INDICY .GT. LONGY ) THEN 
         J2VOIS = LONGY - INDICY
      END IF
C
      DO 4 I=I1VOIS,I2VOIS
         DO 3 J=J1VOIS,J2VOIS
               IV = ABS(I)
               JV = ABS(J)
               IF ( IV .LE. IVISI .AND. JV .LE. JVISI ) THEN
                   GO TO 2
               END IF 
               IPOIN = TETE(I+INDICX,J+INDICY)
  10           CONTINUE  
               IF ( IPOIN .NE. 0  ) THEN
                  DIST = ( COOR(1,IPOIN) - COOR(1,NP) ) ** 2
     +                 + ( COOR(2,IPOIN) - COOR(2,NP) ) ** 2
                  DIST = SQRT(DIST)
                  IF (  POIDS(IPOIN) .NE. 0.  .AND. 
     +             DIST .LE. ALPHA* ( POIDS(NP)+POIDS(IPOIN) ) ) THEN 
                     SORTIE = 'RIEN  ' 
                     RETURN
                  ELSE
                     IPOIN = LINK(IPOIN)
                     GO TO 10
                  END IF
               END IF
 2          CONTINUE
 3       CONTINUE
 4    CONTINUE 
      GO TO 100 
 200  CONTINUE
      SORTIE = 'INSERT'
      LINK(LIBRE) = TETE(INDICX,INDICY)
      TETE(INDICX,INDICY) = LIBRE
      END
