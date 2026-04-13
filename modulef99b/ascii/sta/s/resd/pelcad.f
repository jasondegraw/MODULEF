      SUBROUTINE PELCAD(M,NTDL,NODLIB,NCOL,A)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT: SUPPRIMER LES LIGNES ET LES COLONNES DES DEGRES DE LIBERTE BLOQUE
C ---  UNE MATRICE SYMETRIQUE STOCKEE SOUS FORME 'ATRI'
C
C ENTREES:
C -------
C M     : SUPER TABLEAU DE TRAVAIL
C NTDL  : NOMBRE TOTAL DE DEGRES DE LIBERTE
C NODLIB: NODLIB(I)=NUMERO DU DL LIBRE I
C                   -INDICE SI LE DL EST BLOQUE
C NCOL  : NOMBRE DE COLONNES DE LA MATRICE
C
C MODIFIES:
C ---------
C A     : MATRICE SOUS FORME 'ATRI'
C
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PH DUPAS INRIA JUILLET 90
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER M(*),NODLIB(NTDL)
      DOUBLE PRECISION A(*)
C
      NDECAL = 0
      IA = 0
      DO 1 I=1,NTDL
         IF (NODLIB(I).LT.0) THEN
            NDECAL=NDECAL+I
         ELSE
            DO 2 J=1,I
               IF (NODLIB(J).LT.0) THEN
                  NDECAL=NDECAL+1
               ELSE
                  IA=IA+1
                  A(IA)=A(IA+NDECAL)
               ENDIF
2           CONTINUE
         ENDIF
1     CONTINUE
      END
