      SUBROUTINE VOLU2D(NOP2,COOR,NOP5,IER)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C S.P. VOLU2D : CALCUL DES SURFACES DES ELEMENTS  ( ==> DIAGNOSTIC )
C -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C ---------------------
C NOP2,5   : TABLEAUX 2 ET 5 DE NOPO
C COOR   : TABLEAU DES COORDONNEES DES SOMMETS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS  :  F.PISTRE  PL GEORGE  . INRIA  MARS 82
C ....................................................................
      DIMENSION NOP2(27),NOP5(*),COOR(2,*),NP(20),V1(2),V2(2)
      COMMON/UNITES/LECTEU,IMPRIM,UUUU(30)
  100 FORMAT(' %% ERREUR VOLU2D : ELEMENTS DE SURFACE NEGATIVE')
  110 FORMAT(' L''ELEMENT',I6,' DE CODE ',I6,' A POUR SURFACE : ',G15.7)
  120 FORMAT(' %% ERREUR VOLU2D : ELEMENTS NON 2 D')
C
      NCOPNP = NOP2(4)
      NTRIA = NOP2(8)
      NQUAD = NOP2(9)
      NE2D  = NTRIA + NQUAD
      NE    = NOP2(5)
      NDIM  = NOP2(1)
      IF ( NDIM .NE. 2 ) THEN 
         WRITE (IMPRIM,120)
         CALL TILT
      END IF
      II    = 0
      IND   = 0
      IER   = 0
      DO 7 I=1,NE
         NCGE = NOP5(II + 1)
         NMAE = NOP5(II + 2)
         NNO  = NOP5(II + 4)
         IF (NCGE .NE. 3 .AND. NCGE .NE. 4) GO TO 6
         IND = IND + 1
         IF ( NCOPNP .EQ. 1 ) THEN
            DO 1 J=1,NNO
               NP(J) = NOP5(II + 4 + J)
    1       CONTINUE
         ELSE
            NPO = NOP5(II + 5 + NNO )
            DO 2 J=1,NPO
               NP(J) = NOP5(II + 5 + NNO + J)
    2       CONTINUE
         END IF
         X1    = COOR(1,NP(1))
         X2    = COOR(1,NP(2))
         XNNO  = COOR(1,NP(NCGE))
         Y1    = COOR(2,NP(1))
         Y2    = COOR(2,NP(2))
         YNNO  = COOR(2,NP(NCGE))
         V1(1) = X2 - X1
         V2(1) = XNNO - X1
         V1(2) = Y2 - Y1
         V2(2) = YNNO - Y1
         PV    = V1(1)*V2(2) - V1(2)*V2(1)
         IF ( PV .LE. 0. ) THEN
            IF ( IER .EQ. 0 ) WRITE (IMPRIM,100)
            IER = IER + 1 
C            PRINT *,NCGE,NCOPNP,NPO,NNO,X1,X2,XNNO,
C     +              Y1,Y2,YNNO,V1,V2,(NP(K),K=1,NCGE)
            WRITE (IMPRIM,110) I,NCGE,PV
         END IF
    6    CONTINUE
         IF (IND .EQ. NE2D) RETURN
         II = II + 4 + NNO + NMAE
         IF ( NCOPNP .EQ. 0 ) II = II + 1 + NPO
    7 CONTINUE
      END      
