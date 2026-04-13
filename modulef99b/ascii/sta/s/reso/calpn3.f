      SUBROUTINE CALPN3(NTDL,MAC4,MAC5,MAC7,MAD4,MAD5,IND,MAMAT5)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. CALPN3
C                    -----------
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP CALCULE LES POINTEURS MAC4,MAC5
C ----  CORRESPONDANTS AU 'REMPLISSAGE' DE LA
C       MATRICE EN COURS DE FACTORISATION
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   MAC4,MAC5,MAC7 : LES POINTEURS ASSOCIES
C   IND            : TABLEAU UTILITAIRE
C   MAMAT5         : TAILLE MAXIMALE DU TABLEAU MAC5
C
C   PARAMETRE DE SORTIE:
C   -------------------
C   MAD4 ,MAD5     : LES POINTEURS CHERCHES
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MAC4(NTDL+1),MAC5(*),MAC7(NTDL)
      DIMENSION MAD4(NTDL+1),MAD5(*),IND(NTDL)
C
C     CALCUL DU REMPLISSAGE : TABLEAUX MAD4 ET MAD5
C
      DO 1 I=1,NTDL
         IND(I)=0
1     CONTINUE
      IC1=0
      K1=1
      DO 2 I=1,NTDL
         K2=MAC4(I+1)
         DO 3 K=K1,K2
            J=MAC5(K)
            IND(J)=I
3        CONTINUE
         DO 4 K=K1,MAC7(I)
            J=MAC5(K)
            DO 5 L=MAC7(J)+1,MAC4(J+1)
            JJ=MAC5(L)
            IF(IND(JJ).NE.I) THEN
               IC1=IC1+1
               MAD5(IC1)=JJ
               IND(JJ)=I
            END IF
5        CONTINUE
4        CONTINUE
         MAD4(I+1)=IC1
         K1=K2+1
2     CONTINUE
      MAD4(1)=0
C
C     REUNION DE MAC5 ET MAD5 DANS MAC5
C
      IF(MAD4(NTDL+1).GT.0) THEN
C
C     TEST SUR LA PLACE MEMOIRE
C
      KC2=MAC4(NTDL+1)+MAD4(NTDL+1)
         IF(KC2.GT.MAMAT5) THEN
            PRINT 1000,KC2,MAMAT5
            STOP
         END IF
C
      DO 6 I=NTDL,1,-1
         KC2A=MAC4(I+1)
         KD2=MAD4(I+1)+1
         LC=MAC4(I+1)-MAC4(I)-1
         LD=MAD4(I+1)-MAD4(I)
         MAC4(I+1)=KC2
         MAC5(KC2)=I
         DO 7 J=1,LD
            MAC5(KC2-J)=MAD5(KD2-J)
7        CONTINUE
         KC2=KC2-LD
         DO 8 J=1,LC
            MAC5(KC2-J)=MAC5(KC2A-J)
8        CONTINUE
         KC2=KC2-LC
C     ON ORDONNE LES D.L. DE LA LIGNE I PAR ORDRE CROISSANT
         KC=MAC4(I+1)-1
         DO 9 K=KC2,KC
         DO 9 L=K,KC
            IF(MAC5(K)-MAC5(L)) 9,9,10
10          MACK=MAC5(K)
            MAC5(K)=MAC5(L)
            MAC5(L)=MACK
9        CONTINUE
         KC2=KC2-1
6     CONTINUE
      MAC4(1)=0
      END IF
C
      RETURN
1000  FORMAT(' NOMBRE DE COEFFICIENTS NON NULS DE CA',T41,I8/,
     S       ' SUPERIEUR A LA LIMITE AUTORISEE      ',T41,I8)
      END
