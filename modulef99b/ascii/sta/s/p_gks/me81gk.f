       SUBROUTINE ME81GK(METAF,XMIN,XMAX,YMIN,YMAX)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   LA LIBRAIRIE GKS (TEK-PLOT10) DU LAL OMET D'ECRIRE UNE CARTE ITEM 81
C     (DEFINITION DU CLIPPING RECTANGLE) SUR LA METAFILE.
C    C'EST LE BUT DU PRESENT SOUS-PROGRAMME
C       EN ENTREE:
C       METAF=NUMERO LOGIQUE DE L'UNITE DE SORTIE METAFILE
C       XMIN,XMAX,YMIN,YMAX=CLIPPING RECTANGLE (UNITES NORMALISEES)
C*******************************************************************
C   G. LE MEUR , LAL 1987
C***********************************************************************
       CHARACTER*5 VALID
       CHARACTER*1 V
       DATA VALID/'VALID'/,V/','/
       DATA ICOD/81/,I1/2/,J1/0/,J2/4/
       WRITE (METAF,1) ICOD,I1
 1       FORMAT(I2,I4)
       WRITE (METAF,2) VALID,I1,J1,V,J2,V,J1,V,XMIN,V,XMAX,V,YMIN,V
       WRITE (METAF,3) YMAX,V
 2       FORMAT(A5,I3,5X,3(I1,A1),3(E16.10,A1))
 3       FORMAT(E16.10,A1)
       RETURN
       END
