      SUBROUTINE IMPTAB(M,ML,XM,DM,NTYP,IA,L,NOM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : ECRITURE D'UN TABLEAU CONNAISSANT :
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   SON TYPE   : NTYP
C   SON NOM    : NOM (CHARACTER*4)
C   SON ADRESSE : IA
C   LE NOMBRE DE SES MOTS : L
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 NOM,TEX1(2)*5,TEX2(2)*8
      DOUBLE PRECISION DM
      LOGICAL ML(*)
      DIMENSION M(*),XM(*),DM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,FILL(3)
  100 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(T6,6I12))
  101 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(T3,5E15.7))
  102 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(20L4))
  103 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(20A4))
  104 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(T3,3D25.17))
  105 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(T18,4E15.7))
  106 FORMAT(A5,' : ',2X,A4,' TYPE : ',I2,A8,' : ',/(T28,2D25.17))
      ILANG = IINFO('LANGUE')
      TEX1(1) = ' NOM '
      TEX1(2) = ' NAME'
      TEX2(1) = ' VALEURS'
      TEX2(2) = ' VALUES '
      KK = 1
      IF ( ILANG.EQ.1 ) KK = 2
C
C    ICI IA = C * NBREMO + 1
C    NBREMO = NBRE DE MOTS D UNE VARIABLE DE TYPE NTYP
C
      GOTO (10,11,12,4,15,17,19),NTYP
C
C    TABLEAU D'ENTIERS
C    -----------------
   10 IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,100) TEX1(KK),NOM,NTYP,TEX2(KK),(M(IA-1+I),I=1,L)
      GOTO 9
C
C    TABLEAU DE REELS
C    ----------------
   11 IA1 = (IA-1)
      IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,101) TEX1(KK),NOM,NTYP,TEX2(KK),(XM(IA1+I),I=1,L )
      GOTO 9
C
C    TABLEAU DE LOGIQUES
C    -------------------
   12 IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,102) TEX1(KK),NOM,NTYP,TEX2(KK),(ML(IA-1+I),I=1,L)
      GOTO 9
C
C    TABLEAU DE CARACTERES
C    ---------------------
    4 IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,103) TEX1(KK),NOM,NTYP,TEX2(KK),(M(IA-1+I),I=1,L)
      GOTO 9
C
C    TABLEAU DE REELS DOUBLE PRECISION
C    ---------------------------------
   15 L1=L/2
      IA1 = (IA-1) / 2
      IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,104) TEX1(KK),NOM,NTYP,TEX2(KK),(DM(IA1+I),I=1,L1)
      GOTO 9
C
C    TABLEAU DE COMPLEXES
C    --------------------
   17 IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,105) TEX1(KK),NOM,NTYP,TEX2(KK),(XM(IA-1+I),I=1,L)
      GOTO 9
C
C    TABLEAU DE COMPLEXES DOUBLE PRECISION
C    -------------------------------------
   19 L1=L/2
      IA1 = (IA-1) / 2
      IF(IMPRE.EQ.0) GO TO 9
      WRITE (IMPRIM,106) TEX1(KK),NOM,NTYP,TEX2(KK),(DM(IA1+I),I=1,L1)
    9 RETURN
      END
