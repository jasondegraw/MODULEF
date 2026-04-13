      SUBROUTINE ELAPL3(NOP,CS1,CS2,CS3,CS4,DQ,BEQN,NPO,NOT,TAE6E,
     &                  SGM,NFTAE,NOPTIO,ITT,NTC)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: CALCUL ET ASSEMBLAGE DES SECONDS MEMBRES VARIABLES DANS
C  ---  LES ALGORIHTMES(ELEMENT TRIA2P1D,QUAD2Q1D).CE SOUS-PROGRAMME EST
C       APPELE PAR LE MODULE ELAPLA.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D APPEL :
C  ------------------
C  NOP          : TABLEAU DES NUMEROS DES NOEUDS DE L ELEMENT
C  CS1,CS2,CS3  : COORDONNEES DES SOMMETS 1,2,3
C  DQ           : VECTEUR Q CONCERNE
C  BEQN         : TABLEAU DES SECONDS MEMBRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J.M. VIANO REY
C  ...................................................................
      DOUBLE PRECISION BEQN(*),DQ(*),DMAT(8),BB(8),SGM(8),
     &        X21,Y21,X41,Y41,X32,Y32,X42,Y42,X43,Y43,X31,Y31
      DIMENSION NOP(*),CS1(*),CS2(*),CS3(*),CS4(*),TAE6E(*)
C
      IF(NPO.EQ.3) THEN
C ELEMENT TRIA2P1D
C-----------------
      DMAT(1)=(DBLE(CS2(2))-DBLE(CS3(2)))/2.D0
      DMAT(2)=(DBLE(CS3(2))-DBLE(CS1(2)))/2.D0
      DMAT(3)=(DBLE(CS1(2))-DBLE(CS2(2)))/2.D0
      DMAT(4)=(DBLE(CS3(1))-DBLE(CS2(1)))/2.D0
      DMAT(5)=(DBLE(CS1(1))-DBLE(CS3(1)))/2.D0
      DMAT(6)=(DBLE(CS2(1))-DBLE(CS1(1)))/2.D0
       ELSE
C
C ELEMENT QUAD2Q1D
C-----------------
      DMAT(1)=(DBLE(CS2(2))-DBLE(CS4(2)))/2.D0
      DMAT(2)=(DBLE(CS3(2))-DBLE(CS1(2)))/2.D0
      DMAT(3)=-DMAT(1)
      DMAT(4)=-DMAT(2)
      DMAT(5)=(DBLE(CS4(1))-DBLE(CS2(1)))/2.D0
      DMAT(6)=(DBLE(CS1(1))-DBLE(CS3(1)))/2.D0
      DMAT(7)=-DMAT(5)
      DMAT(8)=-DMAT(6)
      END IF
C
      DO 1 K=1,NPO
      KK=K+NPO
      BB(K)=DMAT(K)*DQ(1)+DMAT(KK)*DQ(3)
      BB(KK)=DMAT(K)*DQ(3)+DMAT(KK)*DQ(2)

    1 CONTINUE
C
      IF(NOPTIO.NE.4) GOTO 100
      IF(ITT.EQ.1) THEN
C       RECHERCHE DES CONTRAINTES INITIALES
         READ(NFTAE)
C       IFENTIFIER LE TABLEAU DES SECONDS MEMBRES
         NOT1=NOT-1        
         ITAS =0
18       ITAS =ITAS +1
         IF(ITAS .EQ. NOT1) GO TO 4
         READ(NFTAE)
         GO TO 18
C
C ----     TABLEAU DES SM
C
    4    READ(NFTAE) LE,LE1,LE2,(TAE6E(I-1),I=2,LE)
C      
         READ(NFTAE)
C           CALL C2PM(BB,TAE6E,NDC,NPO)
C
C          ELSE
C           CALL C2PM(BB,SGM,NDC,NPO)
      END IF
100   DO 20 K=1,NPO
          II=2*NOP(K)
          KK= K+NPO
          BEQN(II-1)=BEQN(II-1)+BB(K)
          BEQN(II)=BEQN(II)+BB(KK)
20    CONTINUE
C
      END
