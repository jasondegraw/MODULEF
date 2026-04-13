      SUBROUTINE PROFM2(NTY,NTDL,MUA,A,MUC,C)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FORMER LA MATRICE C DE PROFIL MUC TEL QUE
C  ---   MUC(I+1)-MUC(I) >= MUA(I+1)-MUA(I)
C      A PARTIR DE A DE PROFIL MUA
C      LES MATRICES A ET C PEUVENT A L APPEL ETRE CONFONDUES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :A.PERRONNET LAN189 ET IRIA PARIS DECEMBRE 1978
C  .....................................................................
      DIMENSION MUA(*),A(*),MUC(*),C(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    4 FORMAT(' %% ERREUR PROFM2 : PROFIL DE C NON SUPERIEUR A CELUI',
     +       ' DE A COLONNE ',I5)
C
      MOT=1
      IF(NTY.GE.5) MOT=2
      NTDL1=NTDL+1
      IF(MUA(2).NE.1) GOTO 10
C
C     A DE PROFIL MUA N EST PAS DIAGONALE
C     -----------------------------------
      LA2=MUA(NTDL1)*MOT+1
      LC2=MUC(NTDL1)*MOT+1
            DO 1 I=1,NTDL
            J=NTDL1-I
            LA1=MUA(J)*MOT+1
            LC1=MUC(J)*MOT+1
            L=LC2-LC1-LA2+LA1
            IF(L) 2,3,3
C
C           PROFIL COMMUN A A ET C
C
    3       L2=LA2-LA1
                 DO 8 I1=1,L2
                 C(LC2-I1)=A(LA2-I1)
    8            CONTINUE
            IF(L) 2,5,6
C
C           PROFIL DE C NON COMMUN A A
C
    6       LC2=LC2-L2
                 DO 7 I1=1,L
                 C(LC2-I1)=0
    7            CONTINUE
    5       LA2=LA1
            LC2=LC1
    1       CONTINUE
      GOTO 20
C
C     A EST DIAGONALE
C     ---------------
   10 LC2=MUC(NTDL1)*MOT
            DO 11 I=1,NTDL
            J=NTDL1-I
            LC1=MUC(J)*MOT
            LA2=J*MOT
C
C           LA DIAGONALE DE A ET C
C
            C(LC2)=A(LA2)
            IF(MOT.EQ.1) GOTO 12
            LC2=LC2-1
            C(LC2)=A(LA2-1)
   12       L=LC2-LC1-1
            IF(L) 2,15,13
C
C           LES COEFFICIENTS NON DIAGONAUX DE C
C
   13       DO 14 I1=1,L
                 C(LC2-I1)=0
   14            CONTINUE
   15       LC2=LC1
   11       CONTINUE
   20 RETURN
C
    2 WRITE (IMPRIM,4) J
      STOP
      END
