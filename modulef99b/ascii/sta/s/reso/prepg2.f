      SUBROUTINE PREPG2(NOE,NTDL,NCODSA,MUNE,NVOIS,N5)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU POINTEUR AMAT5 (SI NCODSA DIFFERENT DE 0)
C  ----
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES  D'ENTREE:
C  --------------------
C  MUNE      : CF TAVOIS
C  NVOIS     : CF TAVOIS
C  N5        : N5=AMAT5 (VOIR PLUS HAUT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : X.DESROCHES A.PERRONNET P.JOLY LAN PARIS 15/10/79
C  ...................................................................
      DIMENSION N5(*),MUNE(*),NVOIS(*)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IMPLEC
     +,INILEC,IFILL
C
      IF(NCODSA) 100,101,102
C     ------   MATRICE SYMETRIQUE   ------
  102 IA=1
      I1 = 0
      DO 1 I=1,NOE
         I2 = NDL(I+1)
         K1=MUNE(I+1)-1
         K2=MUNE(I)-1
         K3=K1-K2
C
C     ON ORDONNE LES VOISINS DU NOEUD I PAR ORDRE CROISSANT
C
         K21 = K2 + 1
         K32 = K2 + K3
         IJKL= K32- 1
         DO 7 II = K21,IJKL
            III = II + 1
            DO 8 KK = III , K32
               IF(NVOIS(II) - NVOIS(KK)) 8,8,9
    9          IJKL1 = NVOIS(II)
               NVOIS(II) = NVOIS(KK)
               NVOIS(KK) = IJKL1
    8       CONTINUE
    7    CONTINUE
C
C   BOUCLE SUR LES D.L. DU NOEUD I
C
         IJKL=I2 - I1
         DO 3 III=1,IJKL
C
C   BOUCLE SUR LES VOISINS ORDONNES DU NOEUD I
C
             DO 4 K=1,K3
                J=NVOIS(K2+K)
                IF(J.EQ.I) GO TO 30
C               BOUCLE SUR LES D.L. DE CHAQUE VOISIN
                IJKL1=NDL(J+1)-NDL(J)
                DO 5 KK=1,IJKL1
                   N5(IA)=NDL(J)+KK
                   IA=IA+1
    5           CONTINUE
                GOTO 4
C
   30           DO 6 KK=1,III
                   N5(IA)=NDL(J)+KK
                   IA=IA+1
    6           CONTINUE
                GOTO 3
    4        CONTINUE
    3     CONTINUE
          I1 = I2
    1  CONTINUE
       RETURN
C     ------   MATRICE NON SYMETRIQUE   ------
  100 IA=1
      I1 = 0
      DO 110 I=1,NOE
         I2 = NDL(I+1)
         K1=MUNE(I+1)-1
         K2=MUNE(I)-1
         K3=K1-K2
C
C     ON ORDONNE LES VOISINS DU NOEUD I PAR ORDRE CROISSANT
C
         K21 = K2 + 1
         K32 = K2 + K3
         IJKL= K32- 1
         DO 107 II = K21,IJKL
            III = II + 1
            DO 108 KK = III , K32
               IF(NVOIS(II) - NVOIS(KK)) 108,108,109
  109          IJKL1 = NVOIS(II)
               NVOIS(II) = NVOIS(KK)
               NVOIS(KK) = IJKL1
  108       CONTINUE
  107    CONTINUE
C        BOUCLE SUR LES D.L. DU NOEUD I
         IJKL=I2 - I1
         DO 103 III=1,IJKL
C
C   BOUCLE SUR LES VOISINS ORDONNES DU NOEUD I
C
            DO 104 K=1,K3
               J=NVOIS(K2+K)
               IF(J-I) 111,113,111
C   BOUCLE SUR LES D.L. DE CHAQUE VOISIN
  111          IJKL1=NDL(J+1)-NDL(J)
               DO 105 KK=1,IJKL1
                  N5(IA)=NDL(J)+KK
                  IA=IA+1
  105          CONTINUE
               GO TO 104
C
C     BOUCLE SUR LES D.L. DU NOEUD I DISTINCTS DE III
C
  113           DO 106 KK=1,IJKL
                   IF(KK-III) 112,106,112
  112              N5(IA)=NDL(I)+KK
                   IA=IA+1
  106           CONTINUE
  104        CONTINUE
C
C                   PRISE EN COMPTE DU III-EME D.L. DU NOEUD I
C
             N5(IA)=NDL(I)+III
             IA=IA+1
  103     CONTINUE
          I1 = I2
  110 CONTINUE
  101 RETURN
      END
