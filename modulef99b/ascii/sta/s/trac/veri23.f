      SUBROUTINE VERI23(NDIM,NCOPNP,NOP4,IPOIN,XX,YY,NOP5,IA,IER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : VERIFIER LA 'SURFACE' DE L'ELEMENT D'ADRESSE IA DANS NOP5
C  ---   I.E. TRIANGLE SI TRIANGLE ET 4 TRIANGLES SI QUADRANGLE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : NDIM,NCOPNP,NOP4,NOP5,IA
C  OUT : IER = 1 SI FAUX , 0 SINON
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  PL GEORGE  . INRIA  1986
C  ...................................................................
      DIMENSION NOP5(*),NP(20),V1(2),V2(2)
      REAL NOP4(*)
C
      IER   = 0
      NCGE = NOP5(IA     )
      IF (NCGE .NE. 3 .AND. NCGE .NE. 4) RETURN
C      NMAE = NOP5(IA + 1 )   OPTIM
      NNO  = NOP5(IA + 3 )
      IF ( NCOPNP .EQ. 1 ) THEN
         DO 1 J=1,NNO
            NP(J) = NOP5(IA + 3 + J)
    1    CONTINUE
      ELSE
         NPO = NOP5(IA + 4 + NNO )
         DO 2 J=1,NPO
            NP(J) = NOP5(IA + 4 + NNO + J)
    2    CONTINUE
      END IF
      X1  = NOP4( NDIM * (NP(1)-1) + 1 )
      X2  = NOP4( NDIM * (NP(2)-1) + 1 )
      X3  = NOP4( NDIM * (NP(3)-1) + 1 )
      Y1  = NOP4( NDIM * (NP(1)-1) + 2 )
      Y2  = NOP4( NDIM * (NP(2)-1) + 2 )
      Y3  = NOP4( NDIM * (NP(3)-1) + 2 )
      IF ( NCGE .EQ. 4 ) THEN
         X4 = NOP4( NDIM * (NP(4)-1) + 1 )
         Y4 = NOP4( NDIM * (NP(4)-1) + 2 )
      END IF
C      ISORT = 0   OPTIM
    3 CONTINUE
      IF ( IPOIN .EQ. NP(1) ) THEN
         X1 = XX
         Y1 = YY
      ELSE IF ( IPOIN .EQ. NP(2) ) THEN
         X2 = XX
         Y2 = YY
      ELSE IF ( IPOIN .EQ. NP(3) ) THEN
         X3 = XX
         Y3 = YY
      END IF
      IF ( NCGE .EQ. 4 ) THEN
         IF ( IPOIN .EQ. NP(4) ) THEN
            X4 = XX
            Y4 = YY
         END IF
      END IF
      V1(1) = X2 - X1
      V2(1) = X3 - X1
      V1(2) = Y2 - Y1
      V2(2) = Y3 - Y1
      PV    = V1(1)*V2(2) - V1(2)*V2(1)
      IF ( PV .LE. 0. ) THEN
         IER = 1
         RETURN
      END IF
      IF ( NCGE .EQ. 4 ) THEN
         PPV = 1.
         V1(1) = X2 - X1
         V2(1) = X4 - X1
         V1(2) = Y2 - Y1
         V2(2) = Y4 - Y1
         PV    = V1(1)*V2(2) - V1(2)*V2(1)
         PPV = PPV * PV
         V1(1) = X3 - X1
         V2(1) = X4 - X1
         V1(2) = Y3 - Y1
         V2(2) = Y4 - Y1
         PV    = V1(1)*V2(2) - V1(2)*V2(1)
         PPV = PPV * PV
         V1(1) = X3 - X2
         V2(1) = X4 - X2
         V1(2) = Y3 - Y2
         V2(2) = Y4 - Y2
         PV    = V1(1)*V2(2) - V1(2)*V2(1)
         PPV = PPV * PV
         IF ( PPV .LE. 0. ) THEN
            IER = 1
            RETURN
         END IF
      END IF
      END
