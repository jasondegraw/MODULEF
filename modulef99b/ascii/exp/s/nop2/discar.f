      SUBROUTINE DISCAR (X0,Y0,X1,Y1,HMIN,LONGUX,LONGUY,A,B,COOR,
     +        POIDS,HCON,IBLOC,JBLOC,ECHAN,HECHAN,MAXECHAN,NBECHAN)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DISCRETISATION D'UNE ARETE SUIVANT LA GRILLE DE CONTROLE
C  --- 
C  OUT :  ECHAN LES COORDONNEES DE LA DISCRETISATION DE A A B (COMPRIS)
C  ---    HECHAN LA TAILLE QUI EST ASSOCIEE A CHAQUE POINTS
C         NBECHAN LE NOMBRE DE POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  ERIC BRIERE DE L'ISLE           INRIA 1993
C  .....................................................................
      INTEGER A,B
      REAL    HCON(0:IBLOC,0:JBLOC),AB(2),NAB
      REAL    COOR(2,*),POIDS(*),X0,Y0,X1,Y1,HMIN         
      INTEGER MAXECHAN,NBECHAN,LONGUX,LONGUY
      REAL    ECHAN(2,MAXECHAN),HECHAN(MAXECHAN),L1
C        
C     ON CHERCHE DANS QUELLE DIRECTION PARAMETRISER: (X OU Y ?)
C      
      AB(1) = COOR(1,B) - COOR(1,A)
      AB(2) = COOR(2,B) - COOR(2,A)
      NAB   = SQRT(AB(1)**2+AB(2)**2) 
C 
      IF ( ABS(AB(1)) / NAB .GE. 0.5 ) THEN  
C
C        ON PARAMETRISE SUIVANT UNE VARIATION DES X :
C        ON PREND POUR "A" CELUI DONT L'ABCISSE EST LA PLUS PETITE
C
         IF (COOR(1,A) .GE. COOR(1,B)) THEN
C           ON PERMUTE A ET B 
            I = A
            A = B
            B = I 
            AB(1)  = - AB(1)
            AB(2)  = - AB(2)
         ENDIF 
C        ON PLACE A EN PREMIER DANS L'ECHANTILLON:
         ECHAN(1,1) = COOR(1,A)      
         ECHAN(2,1) = COOR(2,A)
         HECHAN(1)  = POIDS(A) 
         NBECHAN    = 1 
   
         INDXA = ( COOR(1,A) - X0 ) / REAL(LONGUX)
         INDXB = ( COOR(1,B) - X0 ) / REAL(LONGUX)
         COEF  = AB(2)  / AB(1)
         IF ( INDXB-INDXA + 2 .GT. MAXECHAN ) THEN
            PRINT*,' MAXECHAN INSUFFISANT DANS DISCAR !!!',INDXA,INDXB
            INDXB = MAXECHAN - 2 + INDXA
         ENDIF
         DO 10 I=INDXA+1,INDXB
            NBECHAN = NBECHAN + 1
            ECHAN(1,NBECHAN) = REAL(I*LONGUX) + X0
            ECHAN(2,NBECHAN) = COOR(2,A) + COEF *
     &                       (ECHAN(1,NBECHAN)-COOR(1,A))
            YM = ECHAN(2,NBECHAN) / REAL(LONGUY)
            L1 = YM - AINT(YM)
            INDYM = ( ECHAN(2,NBECHAN) - Y0 ) / REAL(LONGUY)
            HECHAN(NBECHAN) = L1     * HCON(I,INDYM) +
     &                       (1.-L1) * HCON(I,INDYM+1)
            HECHAN(NBECHAN) = MAX( HECHAN(NBECHAN), HMIN)
10       CONTINUE
         NBECHAN = NBECHAN + 1
C        ON PLACE B EN DERNIER DANS L'ECHANTILLON:
         ECHAN(1,NBECHAN) = COOR(1,B)      
         ECHAN(2,NBECHAN) = COOR(2,B)      
         HECHAN(NBECHAN)  = POIDS(B)  
      ELSE  
C
C        ON PARAMETRISE SUIVANT UNE VARIATION DES Y :
C        ON PREND POUR "A" CELUI DONT L'ORDONNEE EST LA PLUS PETITE
C
         IF (COOR(2,A).GE.COOR(2,B)) THEN
C           ON PERMUTE A ET B                                
            I=A
            A=B
            B=I
            AB(1)  = - AB(1)
            AB(2)  = - AB(2) 
         ENDIF 
C        ON PLACE A EN PREMIER DANS L'ECHANTILLON:
         ECHAN(1,1) = COOR(1,A)      
         ECHAN(2,1) = COOR(2,A) 
         HECHAN(1)  = POIDS(A)
         NBECHAN    = 1  
   
         INDYA = ( COOR(2,A) - Y0 ) / LONGUY 
         INDYB = ( COOR(2,B) - Y0 ) / LONGUY
         COEF  = AB(1)/AB(2)
         IF ( INDYB - INDYA + 2 .GT. MAXECHAN ) THEN
            PRINT*,' MAXECHAN INSUFFISANT DANS DISCAR !!!',INDYA,INDYB
            INDYB = MAXECHAN - 2 + INDYA
         ENDIF
         DO 20 I=INDYA+1,INDYB  
            NBECHAN = NBECHAN + 1
            ECHAN(2,NBECHAN) = REAL(I*LONGUY) + Y0 
            ECHAN(1,NBECHAN) = COOR(1,A) + COEF *
     &                       (ECHAN(2,NBECHAN)-COOR(2,A))
            XM    = ECHAN(1,NBECHAN)/REAL(LONGUX)  
            L1    = XM - AINT(XM)       
            INDXM    = ( ECHAN(1,NBECHAN) - X0 ) /REAL(LONGUX)  
            HECHAN(NBECHAN) = L1     * HCON(INDXM,I) +
     &                       (1.-L1) * HCON(INDXM+1,I)  
            HECHAN(NBECHAN) = MAX( HECHAN(NBECHAN), HMIN)
20       CONTINUE
         NBECHAN=NBECHAN+1
C        ON PLACE B EN DERNIER DANS L'ECHANTILLON:
         ECHAN(1,NBECHAN) = COOR(1,B)      
         ECHAN(2,NBECHAN) = COOR(2,B)      
         HECHAN(NBECHAN)  = POIDS(B) 
      ENDIF
      END
