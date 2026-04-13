      SUBROUTINE REMOND(A,B,MU,NTDL,NDSM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    UTILITAIRE REMOND
C    -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE X TEL QUE Y = TL * X AVEC ICI Y=B X=B ET TL=A
C -----  VERSION DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C A     : LA MATRICE TRIANGULAIRE SUPERIEURE L SOUS FORME PROFIL
C B     :  CONTIENT LES VECTEURS X
C MU   : TABLEAU DU PROFIL
C NTDL  : ORDRE DE LA MATRICE
C NDSM  : NOMBRE DE VECTEURS X STOCKES DANS B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C                 A.PERRONNET LAN189 PARIS FEVRIER 1979
C ......................................................................
      DOUBLE PRECISION A,B,X
      DIMENSION A(*),B(*),MU(*)
C
      IF(MU(2) .NE. 1) GOTO 1000
C
C     A=TL N EST PAS DIAGONALE
C     ------------------------
C
      NTDL1=NTDL+1
      IA=MU(NTDL1)+1
      IB=NTDL1
      DO 1 JP=1,NTDL
      JP1=NTDL1-JP
      IAU=MU(JP1+1)-MU(JP1)
      IA=IA-1
      IB=IB-1
      IBN=IB
      DO 10 NC=1,NDSM
      B(IBN)=B(IBN)/A(IA)
      IBN=IBN+NTDL
   10 CONTINUE
      IAU=IAU-1
      IF(IAU) 1,1,8
    8 IBO=IB
      DO 9 IAU2=1,IAU
      IA=IA-1
      IBO=IBO-1
      IBN=IB
      IBB=IBO
      DO 12 NC=1,NDSM
      B(IBB)=B(IBB)-B(IBN)*A(IA)
      IBB=IBB+NTDL
      IBN=IBN+NTDL
   12 CONTINUE
    9 CONTINUE
    1 CONTINUE
      GOTO 2000
C
C     A=TL EST DIAGONALE
C     ------------------
C
 1000 NTDL1=NTDL * NDSM
            DO 1001 JP = 1,NTDL
            X = A(JP)
                 DO 1002 IBB = JP,NTDL1,NTDL
                 B(IBB) = B(IBB) / X
 1002            CONTINUE
 1001       CONTINUE
C
 2000 RETURN
      END
