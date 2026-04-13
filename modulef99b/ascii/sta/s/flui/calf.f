      SUBROUTINE CALF (FE,BE)
C **********************************************************************
C
C BUT :  CALCULER LA CONTRIBUTION DE LA FORCE EXTERIEURE VOLUMIQUE
C -----  AU SECOND MEMBRE ELEMENTAIRE .
C
C PARAMETRES D'ENTREE :
C ---------------------
C TABLEAUX AUXILIAIRES DU COMMON/COMMAT/ CALCULES DANS CALAUX
C FE : TABLEAU DE DIM. (2,3) CONTENANT LES COMPOSANTES X ET Y DE
C     LA FORCE EXTERIEURE AUX NOEUDS MILIEUX DE L'ELEMENT .
C PARAMETRES DE SORTIE :
C ----------------------
C BE : TABLEAU DE DIMENSION 6 CONTENANT LE SECOND MEMBRE ELEMENTAIRE .
C
C **********************************************************************
C PROGRAMMEUR : PH. CAUSSIGNAC , EPFL , FEVRIER 1983 .
C **********************************************************************
      DOUBLE PRECISION BE,SCANN,SQANN,SCATN,SQATN,AIRE,USA,USCOT2,
     +                 ANX,ANY,ATX,ATY,EPS,AS3,XL
      DIMENSION BE(*),FE(2,*),XL(3),EPS(3),
     +IP(3),X(3),Y(3),SCANN(3,3),SQANN(3,3),SCATN(3,3),SQATN(3,3),
     +USCOT2(3),ATX(3),ATY(3),ANX(3),ANY(3)
      COMMON/COMMAT/SCANN,SQANN,SCATN,SQATN,AIRE,USA,USCOT2,
     +ANX,ANY,ATX,ATY,EPS,X,Y
      DATA IP/3,1,2/
C
C     AS3=AIRE/3 , XL(I)=1/(LONGUEUR DU I-EME COTE)
C
      AS3 = AIRE / 3.D0
      DO 1 I=1,3
         XL(I) = DSQRT(3.D0*USCOT2(I))
    1 CONTINUE
C
C     CALCUL DES 6 COMPOSANTES DU SEC. MEMBRE ELEMENTAIRE
C
      DO 10 I=1,3
         BE(I)  = (ANX(I)*FE(1,I) + ANY(I)*FE(2,I)) * XL(I)
         J = I + 3
         BE(J)  = (ATX(I)*FE(1,I) + ATY(I)*FE(2,I))*EPS(I)*XL(I)*AS3
         J = IP(I)
         BE(I) = (ANX(J)*FE(1,J) + ANY(J)*FE(2,J)) * XL(J)  -  BE(I)
         BE(I) = BE(I) * AS3
   10 CONTINUE
C
      END
