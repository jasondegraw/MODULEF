      SUBROUTINE SUPPR5(NBRNOE,NBRINT,NP,NPMAX,COOR,
     +                  NE,LGEOM,GEOM,NQUAD,NOEL,MARQPT,ELMSUP,NNOUVP)  

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ELIMINATION D'ELEMENTS    ..... 
C ---   D'EXACTEMENT TROIS ELEMENTS.
C
C IN :
C --
C NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER.
C NBRINT : NOMBRE DE POINTS INTERNES FOURNIS.
C NPMAX  : MAJORANT DU NOMBRE DE SOMMETS A GENERER.
C NE     : NOMBRE DE TRIANGLES DU MAILLAGE INITIAL.
C
C IN/OUT :
C ------
C NP     : NOMBRE DE POINTS DU MAILLAGE.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE.
C GEOM   : TABLEAU DES NUMEROS DES SOMMETS DES ELEMENTS DU MAILLAGE.
C LGEOM  : LONGUEUR DE CE TABLEAU.
C NQUAD  : NOMBRE DE QUADRANGLES DU MAILLAGE.
C NOEL   : TABLEAU RESTITUANT POUR CHAQUE POINT LES ELEMENTS DONT IL EST
C          SOMMET.
C ELMSUP : TABLEAU DES ELEMENTS SUPPRIMES. 
C MARQPT : TABLEAU DE MARQUE DES POINTS A SUPPRIMER.
C NNOUVP : TABLEAU DE CORRESPONDANCE ANCIEN POINT NOUVEAU POINT.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      INTEGER NBRNOE,NBRINT,NP,NPMAX,NE,LGEOM,NQUAD
      REAL COOR(2,NPMAX)
      INTEGER GEOM(4,NE),NOEL(10,NPMAX)
      INTEGER MARQPT(NPMAX),ELMSUP(NE),NNOUVP(NPMAX)
      INTEGER NUMP(4),G1(4),G2(4)
      INTEGER NEXT(4),PREV(4)                                   
      DATA PREV/4,1,2,3/
      DATA NEXT/2,3,4,1/
                                                                   
      LNOEL = 10

      SEUIL =  1. / 10.

      NBELMS = 0

      NBPFIX = NBRNOE + NBRINT

      CALL AZEROI(1,1,NE,ELMSUP)

      CALL AZEROI(1,1,NPMAX,MARQPT)

      DO 10 I = 1,NQUAD

         NUMP(1) = GEOM(1,I)
         NUMP(2) = GEOM(2,I)
         NUMP(3) = GEOM(3,I)
         NUMP(4) = GEOM(4,I)
                               
         DO 15 L = 1,4

            IF (NOEL(1,NUMP(L)).EQ.3.AND. NUMP(L).GT.NBPFIX) THEN

                CALL MESELQ(COOR,NUMP,1,QUAL,SURFAC,IRET) 
                IF ( QUAL .LT. SEUIL ) THEN 
C                  ---   SIMULER   --- 
                   J = 2 
                   NTJ = NOEL(J,NUMP(L))
                   IF ( NTJ .EQ. I ) THEN 
                      J = J + 1 
                      NTJ = NOEL(J,NUMP(L))
                   END IF 
                   NTJ1 = NTJ 
                   DO 1 K=1,4
                      G1(K) = GEOM(K,NTJ1)
    1              CONTINUE 
                   CALL MESELQ(COOR,G1,1,QUAL1,SURFAC,IRET)  
                   J = J + 1 
                   NTJ = NOEL(J,NUMP(L))
                   IF ( NTJ .EQ. I ) THEN 
                      J = J + 1 
                      NTJ = NOEL(J,NUMP(L))
                   END IF   
                   NTJ2 = NTJ  
                   DO 2 K=1,4
                      G2(K) = GEOM(K,NTJ2)
    2              CONTINUE 
                   CALL MESELQ(COOR,G2,1,QUAL2,SURFAC,IRET) 
                   QUALIN = MIN(QUAL1,QUAL2,QUAL)  
C                  
                   DO 3 K=1,4 
                      IF ( G1(K) .EQ. NUMP(L)) THEN  
                          G1(K) = NUMP(NEXT(NEXT(L)))
                          GO TO 4
                      END IF
    3              CONTINUE 
    4              CONTINUE
                   CALL MESELQ(COOR,G1,1,QUAL1,SURFAC,IRET) 
                   DO 5 K=1,4 
                      IF ( G2(K) .EQ. NUMP(L)) THEN  
                          G2(K) = NUMP(NEXT(NEXT(L)))
                          GO TO 6
                      END IF
    5              CONTINUE 
    6              CONTINUE
                   CALL MESELQ(COOR,G2,1,QUAL2,SURFAC,IRET) 
                   QUALOU = MIN(QUAL1,QUAL2)  
                   IF ( QUALOU .GT. QUALIN .AND. 
     +                  NOEL(1,NEXT(NEXT(L))) .LT. LNOEL-1 ) THEN
C                      ---   FAIRE    ---  
                       CALL SUPPNO(NPMAX,NOEL,NUMP(NEXT(NEXT(L))),I)
                       NTJ = NTJ1
                       K = 1
 25                    CONTINUE
                       IF (GEOM(K,NTJ).NE.NUMP(L)) THEN
                          K = K + 1
                          GOTO 25
                       ENDIF
                       GEOM(K,NTJ) = NUMP(NEXT(NEXT(L)))

                       NOEL(1,NUMP(NEXT(NEXT(L)))) = 
     +                                NOEL(1,NUMP(NEXT(NEXT(L)))) + 1
                       NOEL(NOEL(1,NUMP(NEXT(NEXT(L))))+1,
     +                                     NUMP(NEXT(NEXT(L)))) = NTJ
                       NTJ = NTJ2
                       K = 1
 26                    CONTINUE
                       IF (GEOM(K,NTJ).NE.NUMP(L)) THEN
                          K = K + 1
                          GOTO 26
                       ENDIF
                       GEOM(K,NTJ) = NUMP(NEXT(NEXT(L)))
                      
                       NOEL(1,NUMP(NEXT(NEXT(L)))) = 
     +                                NOEL(1,NUMP(NEXT(NEXT(L)))) + 1
                       NOEL(NOEL(1,NUMP(NEXT(NEXT(L))))+1,
     +                                     NUMP(NEXT(NEXT(L)))) = NTJ
                       CALL SUPPNO(NPMAX,NOEL,NUMP(NEXT(L)),I)
                       CALL SUPPNO(NPMAX,NOEL,NUMP(PREV(L)),I)
                
                       NBELMS = NBELMS + 1
                       ELMSUP(NBELMS) = I
                   
                       MARQPT(NUMP(L)) = 1 
                       GO TO 10
                   ELSE
                       GO TO 15
                   END IF
                ELSE 
                   GO TO 10
                END IF 
C
            END IF

 15      CONTINUE    
 10   CONTINUE                

      CALL RECTAB(NE,NP,NPMAX,NQUAD,GEOM,LGEOM,COOR,NOEL,
     +            ELMSUP,NBELMS,NBRNOE,MARQPT,NNOUVP)

      END
