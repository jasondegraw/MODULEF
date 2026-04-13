      SUBROUTINE DEFGRI
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT:  MONTRER LES DIFFERENTES POSSIBILITES
C     ---   POUR LES TRAITS, SYMBOLES, COULEURS.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. NAILI - LMP -  DECEMBRE 1988
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*3 BUF
      REAL XX(2),YY(2)
      INTEGER COULRF
      EXTERNAL COULRF
C
      SENS   = 0.
      TAILLE = 0.2500
      JEUX   = 0
      EPAIS  = 0.1
      CALL CLEAN
      CALL SZSCRN(XMIN,XMAX,YMIN,YMAX)
      CALL FENTR2(XMIN,XMAX,YMIN,YMAX)
      CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
      CALL INICOL
      CALL DRW3TX(TAILLE,SENS,JEUX) 
      CALL THICK(EPAIS)
      CALL INBCOL(NBCOL) 
C     ------   GRAPHISMES ------  
      DECALX = ( XMAX - XMIN ) / 40.  
      XL =  15. + NBCOL / 16.
      XL = MAX( XL, 20.  )
      DECALY = ( YMAX - YMIN ) / XL
      XX(1) = XMIN + DECALX
      YY(1) = YMAX - DECALY
      CALL LIGH3(-1,-1,COULRF(-1))
      CALL TXT2D(' GRAPHISME ',11,XX(1),YY(1))
      YY(1) = YY(1) - DECALY
      DO 1 J=0,9
         WRITE(BUF,'(I3.3)') J
         CALL TXT2D(BUF,3,XX(1),YY(1))
         XX(1) = XX(1) + DECALX
         XX(2) = XX(1) + DECALX 
         YY(2) = YY(1) 
         CALL DRAW3(J)
         CALL POLY2(XX,YY,2)
         XX(1) = XX(2) + DECALX
    1 CONTINUE 
C     ------   SYMBOLES   ------ 
      CALL DRAW3(0)
      LUXE = 0 
      XX(1) = XMIN  + DECALX
      YY(1) = YY(1) - DECALY
      CALL TXT2D(' SYMBOLES HARD ',15,XX(1),YY(1))
      YY(1) = YY(1) - DECALY
      DO 2 J=1,10
         WRITE(BUF,'(I3.3)') J
         CALL TXT2D(BUF,3,XX(1),YY(1))
         XX(1) = XX(1) + 2. * DECALX
         CALL SYMB2(XX,YY,1,J,LUXE,1)
         XX(1) = XX(1) + DECALX
    2 CONTINUE 
      LUXE = 1 
      XX(1) = XMIN  + DECALX
      YY(1) = YY(1) - DECALY
      CALL TXT2D(' SYMBOLES SOFT ',15,XX(1),YY(1))
      YY(1) = YY(1) - DECALY
      DO 3 J=1,10
         WRITE(BUF,'(I3.3)') J
         CALL TXT2D(BUF,3,XX(1),YY(1))
         XX(1) = XX(1) + 2. *  DECALX
         CALL SYMB2(XX,YY,1,J,LUXE,1)
         XX(1) = XX(1) + DECALX
    3 CONTINUE 
      LUXE = 0
C     ------   EPAISSEURS ------
      XX(1) = XMIN  + DECALX
      YY(1) = YY(1) - DECALY
      CALL TXT2D(' EPAISSEUR ',11,XX(1),YY(1))
      YY(1) = YY(1) - DECALY
      DO 4 J=1,10
         WRITE(BUF,'(I3.3)') J
         CALL TXT2D(BUF,3,XX(1),YY(1))
         XX(1) = XX(1) + DECALX
         XX(2) = XX(1) + DECALX 
         YY(2) = YY(1) 
         CALL THICK(0.25*FLOAT(J))
         CALL POLY2(XX,YY,2)
         XX(1) = XX(2) + DECALX
    4 CONTINUE 
      CALL THICK(EPAIS)
C     ------   TAILLES    ------
      XX(1) = XMIN  + DECALX
      YY(1) = YY(1) - DECALY
      CALL TXT2D(' TAILLE ',8,XX(1),YY(1))
      YY(1) = YY(1) - DECALY
      DO 5 J=1,4
         IF( J .EQ. 1 ) THEN                                     
           TAILL = 0.333
         ELSE IF ( J .EQ. 2 ) THEN                               
           TAILL = 0.667
         ELSE IF ( J .EQ. 3 ) THEN 
           TAILL = 1.00
         ELSE
           TAILL = 0.165                                         
         ENDIF                                                      
         WRITE(BUF,'(I3.3)') J
         CALL DRW3TX(TAILLE,SENS,JEUX) 
         CALL TXT2D(BUF,3,XX(1),YY(1))
         XX(1) = XX(1) + 2 * DECALX
         CALL DRW3TX(TAILL,0.,0)                        
         CALL SYMB2(XX,YY,1,1,LUXE,1) 
         XX(1) = XX(1) + DECALX
    5 CONTINUE
      CALL DRW3TX(TAILLE,SENS,JEUX) 
C     ------   COULEURS   ------
      XX(1) = XMIN  + DECALX
      YY(1) = YY(1) - DECALY
      CALL TXT2D(' COULEUR ',9,XX(1),YY(1))
      YY(1) = YY(1) - DECALY
      K = 0  
      NN = SQRT(FLOAT(NBCOL)) + 1  
      N = MIN(NN,16)
      DO 7 J=0,NBCOL/NN + 1 
         DO 6 I=0,N
            IF(K+1.LE.NBCOL)THEN
              CALL LIGH3(-1,-1,COULRF(K))
              WRITE(BUF,'(I3.3)') K
              CALL TXT2D(BUF,3,XX,YY) 
              XX(1) = XX(1) + DECALX
              CALL SYMB2(XX,YY,1,8,LUXE,1)
              XX(1) = XX(1) + DECALX
            ENDIF
            K=K+1
   6     CONTINUE 
         YY(1) = YY(1) - DECALY
         XX(1) = XMIN  + DECALX
   7  CONTINUE
      CALL LIGH3(-1,-1,COULRF(-2)) 
      END

