      SUBROUTINE FONCAL(COOR,SOL,SOLS,ICHOIX,ALPHA,ISUP,VMIN,VMAX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER A PARTIR DE LA SOLUTION UNE DE SES FONCTIONS
C  ---
C  EN ENTREE :
C  ---------
C  COOR       : LES COORDONNEES DES 3 SOMMETS
C  SOL        : LA SOLUTION EN CES SOMMETS
C  ICHOIX     : CHOIX DE LA FONCTION
C               1 : VALEUR
C               2 : D / DX  3 : D / DY  4 : ABS ( GRAD )
C               5 : ALFA(.) * D / DX  6 : ' DY  7 : ' (4)
C  ICHOIX > 4   L UTILISATEUR DOIT DONNER  ALFA = FUNCTION ALPHA
C  ISUP       : 0  RIEN
C               1  CALCUL DES EXTREMAS DE LA FONCTION CHOISIE
C  EN SORTIE :
C  ---------
C  SOLS       :  VALEUR DE LA FONCTION AUX 3 SOMMETS
C  VMIN,VMAX  : SI ISUP = 1 EXTREMAS DE LA FONCTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : PL GEORGE ( MARROCCO ) INRIA  83
C  ...................................................................
C
      EXTERNAL ALPHA
      DIMENSION COOR(2,*),SOL(*),SOLS(*),IP1(3)
      DATA IP1/2,3,1/
      I1  = 1
      I2  = 2
      I3  = 3
      IF ( ICHOIX .LT. 0) GO TO 11
C
C    CAS APPROX P1 CONFORME
C     ----------------------
      KOPT2 = ICHOIX
C      X1  = COOR(1,I1)   OPTIMISEUR
C      X2  = COOR(1,I2)
C      X3  = COOR(1,I3)
C      Y1  = COOR(2,I1)
C      Y2  = COOR(2,I2)
C      Y3  = COOR(2,I3)
      IF ( ICHOIX .EQ. 0) GO TO 1
      GO TO (1,2,2,2,2,2,2),KOPT2
    1 CONTINUE
C
C    COUPE DE LA FONCTION A
C    ----------------------
      CALL TRTATA(SOL,SOLS,3)
      GO TO 13
    2 CONTINUE
C
C    CALCUL DE GRAD A
C    ----------------
      BX  = 0.
      BY  = 0.
      S   = 0.
      DO 3 L=1,3
         J1  = IP1(L)
         J2  = IP1(J1)
         IJ  = L
         IJ1 = J1
         IJ2 = J2
         S  = S + COOR(1,IJ1)*COOR(2,IJ2) - COOR(1,IJ2)*COOR(2,IJ1)
         BX = BX + ( COOR(2,IJ1) - COOR(2,IJ2) ) * SOL(IJ)
         BY = BY + ( COOR(1,IJ2) - COOR(1,IJ1) ) * SOL(IJ)
    3 CONTINUE
      BX = BX / S
      BY = BY / S
      B  = SQRT( BX*BX + BY*BY )
      GO TO (1,4,5,6,7,7,7),KOPT2
C
C    COUPE DE DA/DX
C    --------------
    4 CONTINUE
      SOLS(1) = BX
      SOLS(2) = BX
      SOLS(3) = BX
      GO TO 13
    5 CONTINUE
C
C    COUPE DE DA/DY
C    --------------
      SOLS(1) = BY
      SOLS(2) = BY
      SOLS(3) = BY
      GO TO 13
    6 CONTINUE
C
C    COUPE DE /GRAD A/
C    -----------------
      SOLS(1) = B
      SOLS(2) = B
      SOLS(3) = B
      GO TO 13
    7 CONTINUE
      ALF = ALPHA(ICHOIX,SOL,COOR,BX,BY,B)
      GOTO (1,4,5,6,8,9,10),KOPT2
    8 CONTINUE
C
C    COUPE DE ALPHA*DA/DX
C    --------------------
      SOLS(1) = BX * ALF
      SOLS(2) = SOLS(1)
      SOLS(3) = SOLS(1)
      GO TO 13
    9 CONTINUE
C
C    COUPE DE ALPHA*DA/DY
C    --------------------
      SOLS(1) = BY * ALF
      SOLS(2) = SOLS(1)
      SOLS(3) = SOLS(1)
      GO TO 13
   10 CONTINUE
C
C    COUPE DE ALPHA*/GRAD A/
C    -----------------------
      SOLS(1) = B * ALF
      SOLS(2) = SOLS(1)
      SOLS(3) = SOLS(1)
      GO TO 13
   11 CONTINUE
C
C    APPROXIMATION P1 NON CONFORME
C    SOL  : VALEURS DE LA FONCTION AUX NOEUDS (MILIEUX DES COTES)
C    COOR : COORDONNEES DES NOEUDS (ET NON DES SOMMETS)
C    ------------------------------------------------------------
      KOPT2 = - ICHOIX
C      X1 = COOR(1,I2) + COOR(1,I3) - COOR(1,I1)   OPTIMISEUR
C      X2 = COOR(1,I3) + COOR(1,I1) - COOR(1,I2)
C      X3 = COOR(1,I1) + COOR(1,I2) - COOR(1,I3)
C      Y1 = COOR(2,I2) + COOR(2,I3) - COOR(2,I1)
C      Y2 = COOR(2,I3) + COOR(2,I1) - COOR(2,I2)
C      Y3 = COOR(2,I1) + COOR(2,I2) - COOR(2,I3)
      GO TO (12,2,2,2,2,2,2),KOPT2
C
C    COUPE DE A
C    ----------
   12 CONTINUE
      SOLS(1) = SOL(I2) + SOL(I3) - SOL(I1)
      SOLS(2) = SOL(I3) + SOL(I1) - SOL(I2)
      SOLS(3) = SOL(I1) + SOL(I2) - SOL(I3)
   13 CONTINUE
      IF ( ISUP .NE. 1) RETURN
      VMIN = MIN(VMIN,SOLS(1),SOLS(2),SOLS(3))
      VMAX = MAX(VMAX,SOLS(1),SOLS(2),SOLS(3))
      END
