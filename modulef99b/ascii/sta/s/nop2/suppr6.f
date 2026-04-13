      SUBROUTINE SUPPR6(NBRNOE,NBRINT,NP,NPMAX,COOR,
     +                  NE,LGEOM,GEOM,NQUAD,NOEL,MARQPT,ELMSUP,NNOUVP,
     +                  MARQEL)  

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
      INTEGER MARQPT(NPMAX),ELMSUP(NE),NNOUVP(NPMAX),MARQEL(NE)
      INTEGER NUMP(4),NPT(4)
      INTEGER NEXT(4),PREV(4),MOD3(3)                                   
      DATA PREV/4,1,2,3/
      DATA NEXT/2,3,4,1/             
      DATA MOD3/2,3,1/
                  
      LNOEL = 10

      NBELMS = 0                                                      

      CALL AZEROI(1,1,NE,ELMSUP)

      CALL AZEROI(1,1,NPMAX,MARQPT)

      CALL AZEROI(1,1,NE,MARQEL)

      DO 10 IEL = NQUAD+1,LGEOM

         IF ( MARQEL(IEL) .EQ. 0 ) THEN

            NBVOIS = 0
            DO 20 J = 1,3
               NPT(J) = GEOM(J,IEL)
 20         CONTINUE
            CALL NOQADJ(NE,GEOM,NPMAX,NOEL,IEL,NPT(1),NPT(2),NELADJ,
     +                  NQUAD) 
            IF ( NELADJ .NE. 0 ) THEN                            
               NUMV = NELADJ                                     
               NP1 = NPT(1)
               NP2 = NPT(2)
               NP3 = NPT(3)
               NBVOIS = NBVOIS + 1
            ENDIF
            CALL NOQADJ(NE,GEOM,NPMAX,NOEL,IEL,NPT(2),NPT(3),NELADJ,
     +                  NQUAD)
            IF ( NELADJ .NE. 0 ) THEN 
               NUMV = NELADJ
               NP1 = NPT(2)
               NP2 = NPT(3)
               NP3 = NPT(1)
               NBVOIS = NBVOIS + 1
            ENDIF
            CALL NOQADJ(NE,GEOM,NPMAX,NOEL,IEL,NPT(3),NPT(1),NELADJ,
     +                  NQUAD)
            IF ( NELADJ .NE. 0 ) THEN 
               NUMV = NELADJ
               NP1 = NPT(3)
               NP2 = NPT(1)
               NP3 = NPT(2)
               NBVOIS = NBVOIS + 1
            ENDIF

            IF ( NBVOIS .EQ. 1 ) THEN
               IF ( NUMV . LE. NQUAD ) THEN
C----------       L'ELEMENT ADJACENT EST UN QUADRANGLE -----------------

                  K = 1
                  IF ( GEOM(K,NUMV) .NE. NP1 ) THEN
                     K = K + 1
                  ENDIF                     
                  NP4 = GEOM(NEXT(K),NUMV)
                  NP5 = GEOM(NEXT(NEXT(K)),NUMV)
               
                  NUMP(1) = NP1
                  NUMP(2) = NP5
                  NUMP(3) = NP2
                  NUMP(4) = NP3
                  CALL MESELQ(COOR,NUMP,1,QUAL,SURFAC,IRET)
                  IF ( IRET .EQ. 0 .AND. NOEL(1,NP5) .LT. LNOEL-1 ) THEN
C----------------    FAIRE LE SWAPPING ---------------------------------
                     GEOM(1,IEL) = NP5
                     GEOM(2,IEL) = NP1
                     GEOM(3,IEL) = NP4

                     GEOM(1,NUMV) = NP1
                     GEOM(2,NUMV) = NP5
                     GEOM(3,NUMV) = NP2
                     GEOM(4,NUMV) = NP3

                     CALL SUPPNO(NPMAX,NOEL,NP2,IEL)
                     CALL CHNGNO(NPMAX,NOEL,NP3,IEL,NUMV)
                     CALL CHNGNO(NPMAX,NOEL,NP4,NUMV,IEL)
                     NOEL(1,NP5) = NOEL(1,NP5) + 1
                     NOEL(NOEL(1,NP5)+1,NP5) = IEL
                  ENDIF
               ELSE
C---------------  L'ELEMENT ADJACENT EST UN TRIANGLE ------------------
                
                  K = 1
                  IF ( GEOM(K,NUMV) .NE. NP1 ) THEN
                     K = K + 1
                  ENDIF
                  NP4 = GEOM(MOD3(K),NUMV) 

                  NUMP(1) = NP1
                  NUMP(2) = NP4
                  NUMP(3) = NP2
                  NUMP(4) = NP3
                  CALL MESELQ(COOR,NUMP,1,QUAL,SURFAC,IRET)
                  IF ( IRET .EQ. 0 ) THEN
C-------------------    CONSTRUIRE UN QUADRANGLE -----------------------
                     DO 30 K = LGEOM+1 , NQUAD+2
                        DO 40 L =1,4
                           GEOM(L,K) = GEOM(L,K-1)
 40                     CONTINUE
 30                  CONTINUE 
                     GEOM(1,NQUAD+1) = NP1 
                     GEOM(2,NQUAD+1) = NP4 
                     GEOM(3,NQUAD+1) = NP2 
                     GEOM(4,NQUAD+1) = NP3
                     NQUAD = NQUAD + 1
                     MARQEL(IEL) = 1
                     MARQEL(NUMV) = 1
                     CALL INSTRI(NE,ELMSUP,NBELMS,IEL)
                     CALL INSTRI(NE,ELMSUP,NBELMS,NUMV)
                  ENDIF
               ENDIF
            ENDIF
         ENDIF
 10   CONTINUE

      CALL RECTAB(NE,NP,NPMAX,NQUAD,GEOM,LGEOM,COOR,NOEL,
     +            ELMSUP,NBELMS,NBRNOE,MARQPT,NNOUVP)
      
      END
