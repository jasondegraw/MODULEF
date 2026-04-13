      SUBROUTINE VOLU3D(NOP2,COOR,NOP5,IER)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C S.P. VOLU3D : CALCUL DES VOLUMES DES ELEMENTS ( ==> DIAGNOSTIC )
C -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C ---------------------
C NOP2   : TABLEAU NOP2
C COOR   : TABLEAU DES COORDONNEES DES SOMMETS
C NOP5   : TABLEAU NOP5
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS  :  F.PISTRE  PL GEORGE  .  INRIA   1984
C ....................................................................
      DIMENSION NOP2(27),NOP5(*),COOR(3,*),V1(3),V2(3),V3(3),PV(3),NP(8)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(//,1X,' %% ERREUR VOLU3D : ELEMENTS DE VOLUME NEGATIF',/)
  110 FORMAT(1X,' L''ELEMENT',I6,' DE CODE ',I6,' A POUR VOLUME : ',
     +       G15.7)
C
      NCOPNP = NOP2(4)
      NTETR = NOP2(10)
      NPENT = NOP2(11)
      NHEXA = NOP2(12)
      NE3D  = NTETR + NPENT + NHEXA
      NE    = NOP2(5)
      II    = 0
      IND   = 0
      IER   = 0
      DO 19 I=1,NE
         NCGE = NOP5(II + 1)
         NMAE = NOP5(II + 2)
         NNO  = NOP5(II + 4)
         IF ( NCGE .LT. 5 ) GO TO 18
         ITYP = NCGE - 4
         IND  = IND + 1
         IF ( NCOPNP .EQ. 1 ) THEN
            DO 1 J=1,NNO
               NP(J) = NOP5(II + 4 + J)
    1       CONTINUE
         ELSE
            NPO = NOP5(II+5+NNO)
            DO 2 J=1,NPO
               NP(J) = NOP5(II + 5 + NNO + J)
    2       CONTINUE
         END IF
         V1(1) = COOR(1,NP(2)) - COOR(1,NP(1))
         V1(2) = COOR(2,NP(2)) - COOR(2,NP(1))
         V1(3) = COOR(3,NP(2)) - COOR(3,NP(1))
         IF ( ITYP .EQ. 1  .OR.  ITYP .EQ. 2 ) THEN
            V2(1) = COOR(1,NP(3)) - COOR(1,NP(1))
            V2(2) = COOR(2,NP(3)) - COOR(2,NP(1))
            V2(3) = COOR(3,NP(3)) - COOR(3,NP(1))
            V3(1) = COOR(1,NP(4)) - COOR(1,NP(1))
            V3(2) = COOR(2,NP(4)) - COOR(2,NP(1))
            V3(3) = COOR(3,NP(4)) - COOR(3,NP(1))
         ELSE IF ( ITYP .EQ. 3 ) THEN
            V2(1) = COOR(1,NP(4)) - COOR(1,NP(1))
            V2(2) = COOR(2,NP(4)) - COOR(2,NP(1))
            V2(3) = COOR(3,NP(4)) - COOR(3,NP(1))
            V3(1) = COOR(1,NP(5)) - COOR(1,NP(1))
            V3(2) = COOR(2,NP(5)) - COOR(2,NP(1))
            V3(3) = COOR(3,NP(5)) - COOR(3,NP(1))
         END IF
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS = 0.
         DO 5 J=1,3
    5       PS = PS + PV(J)*V3(J)
         IF ( PS .LE. 0.) THEN
             IF ( IER .EQ. 0 ) WRITE (IMPRIM,100)
             IER = IER + 1
             WRITE (IMPRIM,110) I,NCGE,PS
         END IF
   18    CONTINUE
         IF (IND .EQ. NE3D) RETURN
         II = II + 4 + NNO + NMAE
         IF ( NCOPNP .EQ. 0 ) II= II + 1 + NPO
   19 CONTINUE
      END
