       SUBROUTINE IMCOO1(M,COOR,DCOOR,NP,NDIM,NTY,NTACOO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :     IMPRESSION DES COORDONNEES DES NP POINTS D UN MAILLAGE
C  ---       DE DIMENSION NDIM , DE TYPE NTY ( REEL OU DOUBLE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  ---------------
C  COOR,DCOOR : LE TABLEAU DES COORDONEES EN SIMPLE OU DOUBLE PRECISION
C  NTACOO     : TYPE DES AXES DE COORDONNEES :   1 : X,Y,Z
C               2 : R,TETA,Z   ,   3 : R,TETA,FI
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU   INRIA
C  ...................................................................
      DOUBLE PRECISION DCOOR
      CHARACTER*6 NAME(2)
      DIMENSION M(*),COOR(NDIM,*),DCOOR(NDIM,*)
  104 FORMAT(1X,9('-')/1X,'| POINT |'/1X,9('-'))
  105 FORMAT(1X,79('-')/2(1X,'| POINT |',5X,'X ',6X,' |',5X,'Y ',
     +5X,' |  ')/1X,79('-'))
  106 FORMAT(1X,107('-')/2(1X,'| POINT |',5X,'X ',6X,' |',5X,'Y ',
     +5X,' |',5X,'Z ',5X,' |  ')/1X,107('-'))
  205 FORMAT(2(8X,42('*'))/2(8X,'* ',A6,' *',2(15X,'*'))
     +      /2(8X,'*',3X,'DU',3X,'*',
     +      '             R *           TETA*')/2(8X,'*  POINT ',
     +         '*',2(15X,'*'))/2(8X,42('*')))
  206     FORMAT(2(6X,58('*'))/2(6X,'* ',A6,' *',3(15X,'*'))/
     +      2(6X,'*',3X,'DU',3X,
     +          '*             R *           TETA* ',
     +    '            Z *')/2(6X,'*  POINT *',3(15X,'*'))/
     +      2(6X,58('*')))
  306     FORMAT(2(6X,58('*'))/2(6X,'* ',A6,' *',3(15X,'*'))/
     +      2(6X,'*',3X,'DU',3X,
     +          '*             R *           TETA* ',
     +    '           PHI*')/2(6X,'*  POINT *',3(15X,'*'))/
     +      2(6X,58('*')))
  103 FORMAT(1X,E15.8)
  107 FORMAT(1X,'|',I6,' | ',2(1X,G12.6,'|'),3X,'|',I6,' | ',
     +  2(1X,G12.6,'|'))
  109 FORMAT(2(1X,39('-'))//)
  108 FORMAT(2(8X,'*',1X,I6,1X,'*',2(1X,D13.7,' *')))
  207 FORMAT(1X,'|',I6,' | ',3(1X,G12.6,'|'),3X,'|',I6,' | ',
     +  3(1X,G12.6,'|'))
  110 FORMAT(2(1X,53('-'))//)
  208 FORMAT(2(6X,'*',1X,I6,1X,'*',3(1X,D13.7,' *')))
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      NAME(1) = 'NUMERO'
      NAME(2) = 'NUMBER'
      I1=NDIM
      GO TO(1,2,3),NTACOO
    1    CONTINUE
C        ------    X,Y,Z   ------
         GOTO(10,11,12) ,I1
   10       WRITE (IMPRIM,104)
            GO TO 500
   11       WRITE (IMPRIM,105)
            GO TO 1000
   12       WRITE (IMPRIM,106)
            GO TO 2000
    2    CONTINUE
C        ------    R,TETA,Z   ------
         GO TO(21,22),I1-1
   21       WRITE (IMPRIM,205) NAME(ILANG+1)
            GO TO 1000
   22       WRITE (IMPRIM,206) NAME(ILANG+1)
            GO TO 2000
    3    CONTINUE
C        ------     R,TETA,PHI   ------
         WRITE (IMPRIM,306) NAME(ILANG+1)
         GO TO 2000
C     -----------------------   NDIM=1   ------------------
  500 CONTINUE
      DO 99 I=1,NP
         WRITE(IMPRIM,103) COOR(1,I)
   99 CONTINUE
      RETURN
C     -----------------------   NDIM=2   ------------------
 1000 CONTINUE
C      ------  REEL SIMPLE   ------
      IF(NTY.EQ.5) GO TO 1001
         N=NP/2
         DO 4 I=1,N
            IP1=2*I-1
            IP2=IP1+1
            WRITE (IMPRIM,107) IP1,(COOR(J,IP1),J=1,NDIM),
     +               IP2,(COOR(J,IP2),J=1,NDIM)
    4    CONTINUE
         IF((NP-2*N).NE.0) WRITE (IMPRIM,107) NP,(COOR(J,NP),J=1,NDIM)
         WRITE (IMPRIM,109)
         RETURN
 1001  CONTINUE
C      ------   REEL DOUBLE   ------
       N=NP/2
       DO 5 I=1,N
          IP1=2*I-1
          IP2=IP1+1
          WRITE (IMPRIM,108) IP1,(DCOOR(J,IP1),J=1,NDIM),
     +               IP2,(DCOOR(J,IP2),J=1,NDIM)
    5 CONTINUE
      IF((NP-2*N).NE.0) WRITE (IMPRIM,108) NP,(DCOOR(J,NP),J=1,NDIM)
      WRITE (IMPRIM,109)
      RETURN
 2000 CONTINUE
C     -----------------------------   NDIM = 3 -------------------
C     ------   REEL SIMPLE   ------
      IF(NTY.EQ.5) GO TO 2001
      N=NP/2
      DO 6 I=1,N
         IP1=2*I-1
         IP2=IP1+1
         WRITE (IMPRIM,207) IP1,(COOR(J,IP1),J=1,NDIM),
     +               IP2,(COOR(J,IP2),J=1,NDIM)
    6 CONTINUE
      IF((NP-2*N).NE.0) WRITE (IMPRIM,207) NP,(COOR(J,NP),J=1,NDIM)
      WRITE (IMPRIM,110)
      RETURN
 2001 CONTINUE
C     ------   REEL DOUBLE   ------
      N=NP/2
      DO 7 I=1,N
         IP1=2*I-1
         IP2=IP1+1
         WRITE (IMPRIM,208) IP1,(DCOOR(J,IP1),J=1,NDIM),
     +               IP2,(DCOOR(IP2,J),J=1,NDIM)
    7 CONTINUE
      IF((NP-2*N).NE.0) WRITE (IMPRIM,208) NP,(DCOOR(J,NP),J=1,NDIM)
      WRITE (IMPRIM,110)
      END
