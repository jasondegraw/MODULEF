      SUBROUTINE TRNOFE(IELEG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LES FENETRES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :  IETAI : 0 TAILLE MAXI DE L'ECRAN
C  --            1 TAILLE FIXEE PAR L'UTILISATEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      COMMON/ COMTRT /IETAI,XMIT,XMAT,YMIT,YMAT
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C     ------ TAILLE DE L'ECRAN :
      CALL SZSCRN(XMIE,XMAE,YMIE,YMAE)
C     ------   TAILLE AUTOMATIQUE OU IMPOSEE ( EN CM )   ------
      IF ( IETAI .EQ. 0 ) THEN
         X1 = XMIE
         X2 = XMAE
         Y1 = YMIE
         Y2 = YMAE
      ELSE
         DIFEX = XMAE - XMIE
         DIFEY = YMAE - YMIE
         ALPHA = DIFEX / DIFEY
         X1 = MAX ( XMIT,XMIE )
         Y1 = MAX ( YMIT,YMIE )
         IF ( DIFEX .GT. DIFEY ) THEN
            X2 = MIN ( XMAT * ALPHA ,XMAE )
            Y2 = MIN ( YMAT,YMAE )
         ELSE
            X2 = MIN ( XMAT,XMAE )
            Y2 = MIN ( YMAT / ALPHA ,YMAE )
         END IF
      END IF
      DIFFX = X2 - X1
      DIFFY = (Y2 - Y1)*.6
      IF ( IELEG .EQ. 1 ) THEN
C        ---   FENETRES 1, 2, 3, 4:
C          LE MAILLAGE
         XMIF(1) = X1
         YMIF(1) = Y1
         XMAF(1) = X1 + 0.7 * DIFFX
         YMAF(1) = Y2
C          LEGENDE
         XMIF(2) = XMAF(1)
         YMIF(2) = Y1 + 0.40 * DIFFY
         XMAF(2) = X2
         YMAF(2) = Y2
C          MENUS (AVEC LEGENDE)
         XMIF(3) = XMAF(1)
         YMIF(3) = Y1
         XMAF(3) = X2
         YMAF(3) = Y1 + 0.30 * DIFFY
C          INDICATION
         XMIF(4) = XMAF(1)
         YMIF(4) = YMAF(3)
         XMAF(4) = X2
         YMAF(4) = YMIF(2)
      ELSE
C        ---   FENETRES 5, 6:
C           LE MAILLAGE
         XMIF(5) = X1
         YMIF(5) = Y1
         XMAF(5) = X2
         YMAF(5) = Y1 + 0.95 * (Y2-Y1)
C          MENUS (SANS LEGENDE)
         XMIF(6) = X1
         YMIF(6) = YMAF(5)
         XMAF(6) = X2
         YMAF(6) = Y2
      END IF
      END
