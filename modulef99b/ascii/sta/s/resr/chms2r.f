      SUBROUTINE CHMS2R(I1,I2,J1,J2,LTA1,A1,MU,LTA,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. CHMS2R
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----   EFFECTUER LA FACTORISATION DE A=L*TL DE CHOLESKY
C         POUR LES LIGNES I1+1 A I2 DE LA PAGE A DE COLONNES J1+1 A J2
C
C PARAMETRES D ENTREE :
C ---------------------
C I1     : NO DE LA LIGNE PRECEDENT LA 1-ERE A TRAITER
C I2     : NO DE LA DERNIERE LIGNE DE A TRAITER
C J1     : NO DE LA COLONNE PRECEDENT LA 1-ERE A TRAITER
C J2     : NO DE LA DERNIERE COLONNE DE A TRAITER
C LTA1   : NO DU COEFFICIENT PRECEDANT LA PAGE DE A1 DE COLONNES J1 A J2
C A1     : PAGE DE A NECESSAIRE A LA FACTORISATION DES LIGNES I1+1 A I2
C MU     : MU(1)=0 MU(I+1)=NO DU I-EME COEFFICIENT DIAGONAL
C LTA    : NO DU COEFFICIENT PRECEDANT LA PAGE A
C A      : LA PAGE DE TRAITEMENT DE LA MATRICE A=TL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS MARS 1978
C ......................................................................
      DOUBLE PRECISION S
      DIMENSION A1(*),A(*),MU(*)
C
      J1P1=J1+1
      I1P1=I1+1
         DO 1 J=J1P1,J2
         MUJ=MU(J+1)
         JMI=J-MUJ+MU(J)+1
         IF(JMI.GT.I2) GOTO 1
         IA=MUJ-LTA-J
         LMI=MAX0(JMI,I1P1)
              DO 2 I=LMI,I2
              MUI=MU(I+1)
              IMI=I-MUI+MU(I)+1
              KMI=MAX0(JMI,IMI)
              S=0.D0
              IA1=MUI-LTA1
              L=I-KMI
              IF(L.EQ.0) GOTO 4
              IAA1=IA1-I+KMI-1
              IAA=IA+KMI-1
                   DO 3 K=1,L
                   S=S+A(IAA+K)*DBLE(A1(IAA1+K))
    3              CONTINUE
    4         A(IA+I)=(A(IA+I)-S)/A1(IA1)
    2         CONTINUE
    1    CONTINUE
      END
