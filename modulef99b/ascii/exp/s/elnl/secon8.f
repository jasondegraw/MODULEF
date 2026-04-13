      SUBROUTINE SECON8(M,F,X,Y,Z,P,NOREF,NONEU,IPRES,NBPRE,NOPRE,
     +   FONINT,EFFORT)
C *******************************************************************
C
C               SOUS-PROGRAMME SECON8
C              ------------------------
C
C *******************************************************************
C ...................................................................
C
C          CALCULE LE SECOND MEMBRE LOCAL SUR UN ELEMENT L PAR
C          P(I)=SOMME(F(X)*PHII)
C          PUIS AJOUTE LES INTEGRALES DE SURFACE
C
C                       ENTREES
C                      =========
C          F(8)           = VALEURS DES FORCES AUX NOEUDS
C          X(8),Y(8),Z(8) = COORDONNEES DES NOEUDS
C          IEPS(3,8)      = COEFFICIENTS DES FONCTIONS DE BASE LOCALES
C          NOREF(6)       = NUMEROS DE REFERENCE DES FACES
C          EFFORT         = EFFORT(I,J,X,Y,Z): FONCTION FOURNIE PAR
C                           L UTILISATEUR QUI DONNE LES VALEURS DES
C                           FORCES SURFACIQUES
C                       SORTIES
C                       =======
C          P(3,8)         = SECOND MEMBRE
C ----------------------------------------------------------------------
C PROGRAMMEUR : PATRICK LE TALLEC L.C.P.C  MARINA VIDRASCU INRIA
C ---------------------------------------------------------------------
       DOUBLE PRECISION F(3,8),P(3,8),XAL,XG,YG,ZG
     +                  ,CF11,CF11Y,CF11YZ,CF11Z,CF12,CF12Z,CF13,CF21
     +                  ,CF21Y,CF21YZ,CF21Z,CF22,CF22Z,CF23,CF31,CF31Y,
     +                  CF31YZ,CF31Z,CF32,CF32Z,CF33,DET,F11,F12,F13,
     +                  F21,F22,F23,F31,F32,F33,FF,X1,X2,X3,X4,X5,
     +                  X6,X7,X8,Y1,Y2,Y3,Y4,Y5,Y6,Y7,Y8,Z1,Z2,Z3,
     +                  Z4,Z6,Z5,Z7,Z8,DESUR,EFFORT
      DIMENSION IND(4,6),DESUR(4),NOREF(6),NONEU(8),IPRES(*),NOPRE(*)
      DIMENSION M(*),X(8),Y(8),Z(8),IEPS(3,8)
      LOGICAL FONINT
      EXTERNAL EFFORT
      DATA IND/1,4,3,2,1,5,8,4,1,2,6,5,5,6,7,8,2,3,7,6,3,4,8,7/
      DATA IEPS/3*-1,1,2*-1,2*1,2*-1,1,-1,2*-1,2*1,-1,1,3*1,-1,2*1/
       DO 111 I = 1,8
       DO 111 J = 1,3
          P(J,I) = 0.D0
          IF (FONINT) THEN
             F(J,I) = EFFOR1(M,J,-1,X(I),Y(I),Z(I))
          ELSE
             F(J,I) = EFFORT(J,-1,X(I),Y(I),Z(I))
          END IF
  111  CONTINUE
C
C    V CALCUL DE L INTEGRALE
C
      XAL = .5773502691
      X1 = X(1)
      Y1 = Y(1)
      Z1 = Z(1)
      X2 = X(2)
      Y2 = Y(2)
      Z2 = Z(2)
      X3 = X(3)
      Y3 = Y(3)
      Z3 = Z(3)
      X4 = X(4)
      Y4 = Y(4)
      Z4 = Z(4)
      X5 = X(5)
      Y5 = Y(5)
      Z5 = Z(5)
      X6 = X(6)
      Y6 = Y(6)
      Z6 = Z(6)
      X7 = X(7)
      Y7 = Y(7)
      Z7 = Z(7)
      X8 = X(8)
      Y8 = Y(8)
      Z8 = Z(8)
      CF11 = .125*(-X1+X2+X3-X4-X5+X6+X7-X8)
      CF21 = .125*(-Y1+Y2+Y3-Y4-Y5+Y6+Y7-Y8)
      CF31 = .125*(-Z1+Z2+Z3-Z4-Z5+Z6+Z7-Z8)
      CF12 = .125*(-X1-X2+X3+X4-X5-X6+X7+X8)
      CF22 = .125*(-Y1-Y2+Y3+Y4-Y5-Y6+Y7+Y8)
      CF32 = .125*(-Z1-Z2+Z3+Z4-Z5-Z6+Z7+Z8)
      CF13 = .125*(-X1-X2-X3-X4+X5+X6+X7+X8)
      CF23 = .125*(-Y1-Y2-Y3-Y4+Y5+Y6+Y7+Y8)
      CF33 = .125*(-Z1-Z2-Z3-Z4+Z5+Z6+Z7+Z8)
      CF11Y = .125*(X1-X2+X3-X4+X5-X6+X7-X8)
      CF21Y = .125*(Y1-Y2+Y3-Y4+Y5-Y6+Y7-Y8)
      CF31Y = .125*(Z1-Z2+Z3-Z4+Z5-Z6+Z7-Z8)
      CF11Z = .125*(X1-X2-X3+X4-X5+X6+X7-X8)
      CF21Z = .125*(Y1-Y2-Y3+Y4-Y5+Y6+Y7-Y8)
      CF31Z = .125*(Z1-Z2-Z3+Z4-Z5+Z6+Z7-Z8)
      CF12Z = .125*(X1+X2-X3-X4-X5-X6+X7+X8)
      CF22Z = .125*(Y1+Y2-Y3-Y4-Y5-Y6+Y7+Y8)
      CF32Z = .125*(Z1+Z2-Z3-Z4-Z5-Z6+Z7+Z8)
      CF11YZ = -.125*(X1-X2+X3-X4-X5+X6-X7+X8)
      CF21YZ = -.125*(Y1-Y2+Y3-Y4-Y5+Y6-Y7+Y8)
      CF31YZ = -.125*(Z1-Z2+Z3-Z4-Z5+Z6-Z7+Z8)
      DO 1 IAL = 1,8
           XG = XAL*DBLE(FLOAT(IEPS(1,IAL)))
           YG = XAL*DBLE(FLOAT(IEPS(2,IAL)))
           ZG = XAL*DBLE(FLOAT(IEPS(3,IAL)))
C          COMPUTATION OF F AND G AT THE GAUSS POINT IAL
C
           F11 = CF11+CF11Y*YG+CF11Z*ZG+CF11YZ*YG*ZG
           F21 = CF21+CF21Y*YG+CF21Z*ZG+CF21YZ*YG*ZG
           F31 = CF31+CF31Y*YG+CF31Z*ZG+CF31YZ*YG*ZG
           F12 = CF12+CF11Y*XG+CF12Z*ZG+CF11YZ*XG*ZG
           F22 = CF22+CF21Y*XG+CF22Z*ZG+CF21YZ*XG*ZG
           F32 = CF32+CF31Y*XG+CF32Z*ZG+CF31YZ*XG*ZG
           F13 = CF13+CF11Z*XG+CF12Z*YG+CF11YZ*XG*YG
           F23 = CF23+CF21Z*XG+CF22Z*YG+CF21YZ*XG*YG
           F33 = CF33+CF31Z*XG+CF32Z*YG+CF31YZ*XG*YG
           DET = F11*(F22*F33-F23*F32)-F12*(F21*F33-F31*F23)
     +           +F13*(F21*F32-F31*F22)
           DO 4 IDIM =1,3
              FF = 0.
              DO 2 J = 1,8
                 FF = FF+F(IDIM,J)*.125*(1.+IEPS(1,J)*XG)*
     +                (1.+IEPS(2,J)*YG)*(1.+IEPS(3,J)*ZG)
    2         CONTINUE
              DO 3 J = 1,8
                 P(IDIM,J) = P(IDIM,J)+FF*.125*(1.+IEPS(1,J)*XG)*
     +                       (1.+IEPS(2,J)*YG)*(1.+IEPS(3,J)*ZG)*DET
    3         CONTINUE
    4      CONTINUE
    1 CONTINUE
C
C     AJOUTER LES INTEGRALES DE SURFACE
C
      DO 51 IFACE = 1,6
         IF (NOREF(IFACE) .NE. 0) THEN
   52       CALL E13SUR(X,Y,Z,IND(1,IFACE),IND(2,IFACE),IND(3,IFACE),
     +                  IND(4,IFACE),4,DESUR)
            DO 510 IN = 1,4
                INJ = IND(IN,IFACE)
                DO 510 IDIM =1,3
                   IF (FONINT) THEN
                      P(IDIM,INJ) = P(IDIM,INJ)+DESUR(IN)*
     +                           EFFOR1(M,IDIM,NOREF(IFACE),X(INJ),
     +                           Y(INJ),Z(INJ))*.25D0
                   ELSE
                      P(IDIM,INJ) = P(IDIM,INJ)+DESUR(IN)*
     +                           EFFORT(IDIM,NOREF(IFACE),X(INJ),
     +                           Y(INJ),Z(INJ))*.25D0
                   END IF
  510       CONTINUE
            DO 520 IP = 1,NBPRE
               IF (NOREF(IFACE) .EQ. NOPRE(IP)) THEN
                  IPRES(2)      = IPRES(2) + 1
                  IDEB          = IPRES(1) + 1
                  IPRES(IDEB)   = NOREF(IFACE)
                  IPRES(IDEB+1) = 4
                  IPRES(IDEB+2) = NONEU(IND(1,IFACE))
                  IPRES(IDEB+3) = NONEU(IND(2,IFACE))
                  IPRES(IDEB+4) = NONEU(IND(3,IFACE))
                  IPRES(IDEB+5) = NONEU(IND(4,IFACE))
                  IPRES(1)      = IPRES(1) + 6
                  GO TO 51
               END IF
  520       CONTINUE
         END IF
   51 CONTINUE
      END
