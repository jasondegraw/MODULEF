      SUBROUTINE GXYTK4(X,Y,ic,mouse,n)
      integer n
      CHARACTER*1 IC,mouse(n)
      real X,Y
C     X,Y SONT EN COORDONNEES ECRAN
C
      CHARACTER*1 SUB,ESC,GS
      CHARACTER BUF*5
c      PARAMETER(SUB=CHAR(26),ESC=CHAR(27),GS=CHAR(29))
C
      INTEGER MSBX,LSBX,MSBY,LSBY
      INTEGER MASQ5
      PARAMETER (MASQ5=31)
      REAL PIXEL,CM
C       PIXEL = TAILLE DE L'ECRAN EN PIXELS   (LARGEUR)
      PARAMETER(PIXEL=4096.)
C       CM = TAILLE DE L'ECRAN EN CENTIMETRES   (LARGEUR)
      PARAMETER(CM=35.75)
      COEF=CM/PIXEL
C
C
C
2     continue
      SUB=CHAR(26)
      ESC=CHAR(27)
      GS=CHAR(29)
C     PASSAGE EN MODE GRAPHIQUE
      BUF=' '
C     PASSAGE EN CURSOR
      CALL WRITEK( ESC // SUB )
C     LECTURE DU RENVOIE DU CURSEUR
      READ(*,'(A5)',err=1,end=1)BUF
      IC=BUF(1:1)
      MSBX=AND(ICHAR(BUF(2:2)),MASQ5)
      LSBX=AND(ICHAR(BUF(3:3)),MASQ5)
      MSBY=AND(ICHAR(BUF(4:4)),MASQ5)
      LSBY=AND(ICHAR(BUF(5:5)),MASQ5)
      iX=LSBX+(2**5)*MSBX
      iY=LSBY+(2**5)*MSBY
      iX=4*iX
      iY=4*iY
      x=ix
      y=iy
      x=x*coef
      y=y*coef
      PRINT*,' '
      RETURN
 
1     continue
      print*,'Erreur de lecture du curseur, recommencez'
      goto 2
      END
