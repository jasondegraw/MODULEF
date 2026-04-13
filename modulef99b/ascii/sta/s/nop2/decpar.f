      SUBROUTINE DECPAR (ECHAN,HECHAN,NBECHAN,COOR,POIDS,NBRNEW,NPMAX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CREATION DE NOUVEAU POINTS SUR UNE ARETE SUIVANT LA 
C  ---    DISCRETISATION  
C  IN  :  ECHAN,HECHAN POSITIONS ET TAILLES ASSOCIEES DES NBECHAN POINTS
C  --     DE L'ECHANTILLONAGE.
C  OUT :  NBRNEW POSITION DU DERNIER POINT DANS COOR.
C  ---           
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  !! ATTENTION !! LES SOMMETS DOIVENT ETRE ORDONNE DANS COOR
C                  DE MANIERE A CE QUE LE 1ER SOIT LE PLUS PRES DU
C                  DEBUT DE L'ECHANTILLONAGE ET LES AUTRES DE MEME A
C                  LA SUITE.
C      EN EFFET, JE DOIT POUVOIR RETROUVER FACILEMENT LES NOUVELLES 
C      ARETES.        
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  ERIC BRIERE DE L'ISLE           INRIA 1993
C  .....................................................................

      INTEGER NBECHAN
      REAL    ECHAN(2,NBECHAN),HECHAN(NBECHAN),COOR(2,NPMAX)
      REAL    WEICON,PIVOT(2),XYIP(2),POIDS(NPMAX)

      RAP3   = 0.77
      EPSR   = 5.E-02
      EPSR   = 1.E-06
CPP+
      ALPHA = 0
      XYIP(1) = 0                
      XYIP(2) = 0                

               KDEB = 1
               KFIN = NBECHAN - 1 
               WEICON   = HECHAN(1)
               PIVOT(1) = ECHAN(1,1)
               PIVOT(2) = ECHAN(2,1) 
               IPIVOT = 1
C              ON CHERCHE SUR ECHAN LA VALEUR WEICON : 
    9          CONTINUE
               DO 8 K=KDEB,KFIN  
                  IF ( IPIVOT .EQ. K ) THEN  
                     DIST = 0.
                  ELSE
                     DIST = SQRT( ( PIVOT(1) - ECHAN(1,K) )**2 
     +                    +       ( PIVOT(2) - ECHAN(2,K) )**2 )
                  END IF
                  HK1 = SQRT( ( PIVOT(1) - ECHAN(1,K+1) )**2 
     +                +       ( PIVOT(2) - ECHAN(2,K+1) )**2 )
                  IF ( WEICON .GE. DIST .AND. WEICON .LT. HK1 ) THEN 
                     IF ( IPIVOT .EQ. K ) THEN
                       DIST = SQRT( ( PIVOT(1) - ECHAN(1,K) )**2 
     +                      +       ( PIVOT(2) - ECHAN(2,K) )**2 )
                       ALPHA = ( DIST + WEICON ) /  
     +                         SQRT( (ECHAN(1,K+1)-ECHAN(1,K))**2
     +                            +  (ECHAN(2,K+1)-ECHAN(2,K))**2 )
                     ELSE
                       ALPHA = (WEICON - DIST) / (HK1 - DIST )
                     ENDIF
                     IP = IP + 1  
                     IF ( ALPHA .LT. EPSR ) THEN
                        ALPHA = 0.
                     ELSE IF ( ALPHA .GT. 1. - EPSR ) THEN
                        ALPHA = 1.
                     END IF
                     XYIP(1) =  ECHAN(1,K) 
     +                       - ALPHA * (ECHAN(1,K) - ECHAN(1,K+1))
                     XYIP(2) =  ECHAN(2,K) 
     +                       - ALPHA * (ECHAN(2,K) - ECHAN(2,K+1)) 
                     WEICON  = HECHAN(K) 
     +                       - ALPHA * (HECHAN(K) - HECHAN(K+1)) 
C                    ---------------------------------------------- 
C                    ------   DEBUT REPORT TEMPORAIRE BETE   ------  
                     NBRNEW=NBRNEW+1
                     IF (NBRNEW.GT.NPMAX) THEN
                        PRINT*,'MANQUE DE PLACE POUR ',
     +                         'COOR DANS DECPAR !!! ',NPMAX
                        NBRNEW=NPMAX
                        RETURN
C                        CALL TILT
                     ENDIF
                     COOR(1,NBRNEW)   = XYIP(1)
                     COOR(2,NBRNEW)   = XYIP(2)
                     POIDS(NBRNEW) = WEICON 
C                    ------   FIN REPORT   ------------------------  
C                    ----------------------------------------------
                     KDEB   = K 
                     IPIVOT = K 
                     PIVOT(1) = XYIP(1)
                     PIVOT(2) = XYIP(2) 
                     GO TO 9
                  END IF
    8          CONTINUE
C              ---   LIGNE TRAITEE : ON REGARDE LE DERNIER POINT :
               WEICON = HECHAN(NBECHAN) 
               DIST   =  SQRT( ( ECHAN(1,NBECHAN) - XYIP(1) ) **2 
     +                +        ( ECHAN(2,NBECHAN) - XYIP(2) ) **2 )
               IF ( DIST .LT.   RAP3 * WEICON ) THEN 
                  NBRNEW = NBRNEW - 1
               END IF 
               END

