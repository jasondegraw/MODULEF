      SUBROUTINE SUPPR4(NBRNOE,NBRINT,NP,NPMAX,COOR,
     +                  NE,LGEOM,GEOM,NQUAD,NOEL,MARQPT,ELMSUP,NNOUVP)  
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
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
      INTEGER GEOM(4,NE),NOEL(10,NPMAX),SIMP(4)
      INTEGER MARQPT(NPMAX),ELMSUP(NE),NNOUVP(NPMAX)
      INTEGER MOD4(4),MOD3(3)
      DATA MOD4/2,3,4,1/
      DATA MOD3/2,3,1/
                                     
      LNOEL = 10

      DO 10 I = 1,NQUAD
         
         INDIC = 0
         
         J = 1
 20      CONTINUE
         IF ((J.LE.4).AND.(INDIC.EQ.0)) THEN

C---- ON NUMEROTE LES SOMMETS DU QUADRANGLE I. -------------------------

            NP1 = GEOM(J,I)
            NEA1 = NOEL(1,NP1)
            J1 = MOD4(J) 
            NP2 = GEOM(J1,I)
            NEA2 = NOEL(1,NP2)
            J1 = MOD4(J1)
            NP3 = GEOM(J1,I)
            NEA3 = NOEL(1,NP3)
            J1 = MOD4(J1)
            NP4 = GEOM(J1,I)
            NEA4 = NOEL(1,NP4)
               
            IF ((NP1.GT.NBRNOE).AND.(NP2.GT.NBRNOE).AND.(NP3.GT.NBRNOE)
     +           .AND.(NP4.GT.NBRNOE).AND.((NEA1+NEA2).GE.9)) THEN

C---- ON DETERMINE L'ELEMENT NQAQI ADJACENT AU QUADRANGLE I PAR L'ARETE
C---- D'EXTREMITES NP1 ET NP2. -----------------------------------------
 
               CALL NOQADJ(NE,GEOM,NPMAX,NOEL,I,NP1,NP2,NQAQI,NQUAD)

               IF (NQAQI.LE.NQUAD) THEN

C---- ON DETERMINE L'INDICE K TEL QUE GEOM(K,NQAQI) = NP1. -------------

                  K = 1 
    5             CONTINUE
                  IF ( GEOM(K,NQAQI).NE.NP1 ) THEN
                     K = K + 1 
                     GO TO 5 
                  END IF

C---- ON NUMEROTE LES AUTRES POINTS DU QUADRANGLE NQAQI. ---------------

                  K1 = MOD4(K)
                  NP5 = GEOM(K1,NQAQI)
                  NEA5 = NOEL(1,NP5)
                  K1 = MOD4(K1)
                  NP6 = GEOM(K1,NQAQI)
                  NEA6 = NOEL(1,NP6)
                                
                  NBPAS1 = 0
                  NBPAS2 = 0

                  IF ((NP5.GT.NBRNOE).AND.(NP6.GT.NBRNOE)) THEN

                     NEA12 = NEA1 + NEA2
                     NEA35 = NEA3 + NEA5
                     NEA46 = NEA4 + NEA6

 30                  CONTINUE
                     IF ( NEA35 .LE. NEA46 .OR. NBPAS1.EQ.-1 ) THEN
                        NBPAS1 = 1
                        IF ( NEA12 - NEA35 .GE. 3 ) THEN
                           SIMP(1) = NP5
                           SIMP(2) = NP3
                           SIMP(3) = NP4
                           SIMP(4) = NP1 
                           CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                           IF ( IRET .EQ. 0 ) THEN
                              SIMP(1) = NP3
                              SIMP(2) = NP5
                              SIMP(3) = NP6
                              SIMP(4) = NP2 
                              CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                              IF ( IRET .EQ. 0              .AND.
C                              IF ( IRET .NE. 2 .AND. IRET .NE. 3 .AND.
     +                             NOEL(1,NP3) .LT. LNOEL-1 .AND. 
     +                             NOEL(1,NP5) .LT. LNOEL-1 ) THEN
                                 GEOM(1,I) = NP5
                                 GEOM(2,I) = NP3
                                 GEOM(3,I) = NP4
                                 GEOM(4,I) = NP1
                                 GEOM(1,NQAQI) = NP3
                                 GEOM(2,NQAQI) = NP5
                                 GEOM(3,NQAQI) = NP6
                                 GEOM(4,NQAQI) = NP2  
                                 INDIC = 1 
                                 NOEL(1,NP3) = NOEL(1,NP3) + 1
                                 NOEL(NOEL(1,NP3)+1,NP3) = NQAQI
                                 NOEL(1,NP5) = NOEL(1,NP5) + 1
                                 NOEL(NOEL(1,NP5)+1,NP5) = I
                                 CALL SUPPNO(NPMAX,NOEL,NP2,I)
                                 CALL SUPPNO(NPMAX,NOEL,NP1,NQAQI) 
                                 J = J + 1 
                                 GO TO 20
                              END IF
                           END IF 
                        ELSE
                           J = J + 1
                           GO TO 20 
                        END IF
                     END IF
                     IF ( NEA12 - NEA46 .GE.3 .AND. NBPAS2 .EQ. 0) THEN
                        NBPAS2 = 1
                        SIMP(1) = NP4
                        SIMP(2) = NP6
                        SIMP(3) = NP2
                        SIMP(4) = NP3 
                        CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                        IF ( IRET .EQ. 0 ) THEN
                           SIMP(1) = NP6
                           SIMP(2) = NP4
                           SIMP(3) = NP1
                           SIMP(4) = NP5
                           CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                           IF ( IRET .EQ. 0              .AND.
C                           IF ( IRET .NE. 2 .AND. IRET .NE. 3 .AND.
     +                          NOEL(1,NP4) .LT. LNOEL-1 .AND.
     +                          NOEL(1,NP6) .LT. LNOEL-1 ) THEN
                              GEOM(1,I) = NP4
                              GEOM(2,I) = NP6
                              GEOM(3,I) = NP2
                              GEOM(4,I) = NP3
                              GEOM(1,NQAQI) = NP6
                              GEOM(2,NQAQI) = NP4
                              GEOM(3,NQAQI) = NP1
                              GEOM(4,NQAQI) = NP5 
                              INDIC = 1
                              NOEL(1,NP4) = NOEL(1,NP4) + 1
                              NOEL(NOEL(1,NP4)+1,NP4) = NQAQI
                              NOEL(1,NP6) = NOEL(1,NP6) + 1
                              NOEL(NOEL(1,NP6)+1,NP6) = I
                              CALL SUPPNO(NPMAX,NOEL,NP2,NQAQI)
                              CALL SUPPNO(NPMAX,NOEL,NP1,I) 
                              J = J + 1
                              GO TO 20
                           ELSEIF (NBPAS1.EQ.0)THEN
                              NBPAS1=-1
                              GOTO 30
                           END IF             
                        ELSEIF (NBPAS1.EQ.0)THEN
                           NBPAS1=-1
                           GOTO 30
                        END IF
                     END IF
                   
                  ENDIF

               ELSE

C%%%% CAS OU L'ELEMENT ADJACENT EST UN TRIANGLE.
C---- ON DETERMINE L'INDICE K TEL QUE GEOM(K,NQAQI) = NP1. -------------
                                     
                  K = 1
    6             CONTINUE
                  IF ( GEOM(K,NQAQI).NE.NP1 ) THEN
                     K = K + 1 
                     GO TO 6
                  END IF

C---- ON NUMEROTE LE TROISIEME POINT DU TRIANGLE NQAQI. ---------------

                  NP5 = GEOM(MOD3(K),NQAQI)
                  NEA5 = NOEL(1,NP5)

                  NEA12 = NEA1 + NEA2
                  NEA13 = NEA1 + NEA3
                  NEA24 = NEA2 + NEA4

                  NBPAS1 = 0
                  NBPAS2 = 0
                  
 40               CONTINUE                    
                  IF (NEA13 .LE. NEA24 .OR.NBPAS1.EQ.-1) THEN
                     NBPAS1 = 1
                     IF ((NEA12-NEA13).GE.2) THEN
                                          
                        SIMP(1) = NP3
                        SIMP(2) = NP1
                        SIMP(3) = NP5
                        SIMP(4) = NP2

                        CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)

                        IF ( IRET.EQ. 0 .AND. 
C                        IF ( IRET .NE. 2 .AND. IRET .NE. 3 .AND.
     +                       NOEL(1,NP3) .LT. LNOEL-1 ) THEN

                           INDIC = 1
                       
                           GEOM(1,I) = NP3
                           GEOM(2,I) = NP1
                           GEOM(3,I) = NP5
                           GEOM(4,I) = NP2
                     
                           GEOM(1,NQAQI) = NP1
                           GEOM(2,NQAQI) = NP3
                           GEOM(3,NQAQI) = NP4
                      
                           NOEL(1,NP3) = NOEL(1,NP3) + 1
                           NOEL(NOEL(1,NP3)+1,NP3) = NQAQI
                              
                           CALL SUPPNO(NPMAX,NOEL,NP2,NQAQI)
                           CALL CHNGNO(NPMAX,NOEL,NP4,I,NQAQI)
                           CALL CHNGNO(NPMAX,NOEL,NP5,NQAQI,I)
                           
                           J = J + 1
                           GOTO 20
                         
                        ENDIF
                     
                     ELSE

                        J = J + 1
                        GOTO 20
     
                     ENDIF

                  ENDIF
                  
                  IF ((NEA12-NEA24).GE.2 .AND. NBPAS2.EQ.0) THEN
                     NBPAS2 = 1
                     SIMP(1) = NP2
                     SIMP(2) = NP4
                     SIMP(3) = NP1
                     SIMP(4) = NP5

                     CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                     
                     IF ( IRET.EQ.0 .AND.
C                     IF ( IRET .NE. 2 .AND. IRET .NE. 3 .AND.
     +                    NOEL(1,NP4) .LT. LNOEL-1 ) THEN   

                        INDIC = 1
                     
                        GEOM(1,I) = NP2
                        GEOM(2,I) = NP4
                        GEOM(3,I) = NP1
                        GEOM(4,I) = NP5
                     
                        GEOM(1,NQAQI) = NP4
                        GEOM(2,NQAQI) = NP2
                        GEOM(3,NQAQI) = NP3
                        
                        NOEL(1,NP4) = NOEL(1,NP4) + 1
                        NOEL(NOEL(1,NP4)+1,NP4) = NQAQI
                         
                        CALL SUPPNO(NPMAX,NOEL,NP1,NQAQI)
                        CALL CHNGNO(NPMAX,NOEL,NP3,I,NQAQI)
                        CALL CHNGNO(NPMAX,NOEL,NP5,NQAQI,I)

                        J = J + 1
                        GOTO 20
                        
                     ELSEIF (NBPAS1.EQ.0)THEN
                        NBPAS1=-1
                        GOTO 40
                     ENDIF
                      
                  ENDIF
   
C%%%% FIN DU TRAITEMENT DU CAS OU L'ELEMENT ADJACENT EST UN TRIANGLE

               ENDIF

            ENDIF

            J = J + 1

            GOTO 20 

         ENDIF
         
 10   CONTINUE

      END
