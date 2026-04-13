      SUBROUTINE CQUAD1(NE,NTCOUR,K,NQUAD,SIMP,GEOM,VOIS,AVOI,VSBA,
     +                  NPMAX,COOR,NOEL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CONSTRUIT UN QUADRANGLE A PARTIR DE DEUX TRIANGLES.
C ---
C IN :
C --
C NE     : NOMBRE DE TRIANGLES DU MAILLAGE.
C NTCOUR : NUMERO DU TRIANGLE COURANT.
C K      : NUMERO DE L'ARETE D'ADJACENCE ENTRE LE TRIANGLE COURANT ET
C          UN TRIANGLE MARQUE A PARTIR DU TRIANGLE COURANT ET NON ENCORE
C          UTILISE POUR FORMER UN QUADRANGLE.
C SIMP   : TABLEAU DES NUMEROS DES SOMMETS DES TRIANGLES.
C VOIS   : TABLEAU DES NUMEROS DES ELEMENTS VOISINS DES TRIANGLES.
C AVOI   : TABLEAU DES NUMEROS DES ARETES VOISINES DES TRIANGLES.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE. 
C IN/OUT :
C ------
C NQUAD  : NOMBRE DE QUADRANGLES GENERES.      
C GEOM   : TABLEAU DES NUMEROS DES SOMMETS DES QUADRANGLES.
C VSBA   : TABLEAU DE VISIBILITE DES ARETES.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.F. BOUGEL INRIA SIMULOG 1993
C ......................................................................
      INTEGER NE,NTCOUR,K,NPMAX
      INTEGER SIMP(3,NE),VOIS(3,NE),AVOI(3,NE)
      INTEGER NQUAD
      INTEGER GEOM(4,NE),VSBA(NE),NOEL(10,NPMAX)
      REAL COOR(2,NPMAX)

      INTEGER G(4),NEXT(3),PREV(3),NOVOIS(4)
      DATA NEXT /2,3,1/
      DATA PREV /3,1,2/
                                          
      LNOEL = 10

      G(1)  = SIMP(K,NTCOUR)
      G(2)  = SIMP(NEXT(K),NTCOUR)
      NTADJ = VOIS(K,NTCOUR)
      L     = AVOI(K,NTCOUR)
      G(3)  = SIMP(L,NTADJ)
      G(4)  = SIMP(NEXT(L),NTADJ)
C     ---   VOISINS ACTIFS :
CC      IVOI1 = VOIS(PREV(K),NTCOUR) 
CC      IVOI2 = VOIS(NEXT(L),NTADJ)
CC      IF ( IVOI1 .LE. 0  .AND. IVOI2 .LE. 0 ) THEN  
CC         CALL MESELQ(COOR,G,1,QUAL,SURFAC,IRET)
CC         IF ( IRET .NE. 0 ) THEN 
CC            RETURN 
CC         END IF
CC      END IF 
CC      IVOI1 = VOIS(NEXT(K),NTCOUR) 
CC      IVOI2 = VOIS(PREV(L),NTADJ)
CC      IF ( IVOI1 .LE. 0  .AND. IVOI2 .LE. 0 ) THEN  
CC         CALL MESELQ(COOR,G,1,QUAL,SURFAC,IRET)
CC         IF ( IRET .NE. 0 ) THEN 
CC            RETURN 
CC         END IF
CC      END IF 

      NOVOIS(1) = VOIS(NEXT(K),NTCOUR)
      NOVOIS(2) = VOIS(PREV(K),NTCOUR)
      NOVOIS(3) = VOIS(NEXT(L),NTADJ)
      NOVOIS(4) = VOIS(PREV(L),NTADJ)
              
      NBARFR = 0
      DO 5 I = 1,4
         IF ( NOVOIS(I) .LE. 0 ) THEN 
            NBARFR = NBARFR + 1
         ENDIF
 5    CONTINUE  
      IF ( NBARFR .GE. 2 ) THEN  
         CALL MESELQ(COOR,G,1,QUAL,SURFAC,IRET)
         IF ( IRET .NE. 0 ) THEN
            RETURN
         ENDIF
      ENDIF

      IF (NOEL(1,G(1)) .LT. LNOEL-1 .AND.
     +    NOEL(1,G(2)) .LT. LNOEL-1 .AND.
     +    NOEL(1,G(3)) .LT. LNOEL-1 .AND.
     +    NOEL(1,G(4)) .LT. LNOEL-1) THEN
C
         NQUAD = NQUAD + 1

C---- CONSTRUCTION DU QUADRANGLE ---------------------------------------

         GEOM(1,NQUAD) = G(1)
         GEOM(2,NQUAD) = G(2)
         GEOM(3,NQUAD) = G(3)
         GEOM(4,NQUAD) = G(4)

C---- MISE A JOUR DU TABLEAU DE VISIBILITE DES ARETES ------------------

         VSBA(NTCOUR) = K
         VSBA(NTADJ) = L

C---- MISE A JOUR DU TABLEAU NOEL --------------------------------------

         DO 10 I=1,4
            NOEL(1,G(I)) = NOEL(1,G(I)) + 1
            NOEL(NOEL(1,G(I))+1,G(I)) = NQUAD
 10      CONTINUE
         
      ENDIF

      END
