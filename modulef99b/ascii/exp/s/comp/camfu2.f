      SUBROUTINE CAMFU2(M,XM,NFNOPO,NINOPO,SIGMAW,DONNEE,NNOEU,XY,FORC)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES MICROCONTRAINTES SIGMIC(6,NDSM) = PRODUIT DES
C  ---   SIGMA(I,J) DE W(R,S) PAR LES NDSM (=6) DEFORMATIONS
C        ELEMENTAIRES EPS(K,H) DE U0.
C                KH                              KH
C --- [ SIGMAW (W  )] * EPS (U0)  ;   [ SIGMAW (W  )* N ] * EPS (U0)
C             IJ           KH                 IJ       J       KH
C  OUT : SUR NFIC
C  ---
C  NE , NNOEU     ( NOMBRE D'ELEMENTS ET NOMBRE POINTS SUR INTERFACE )
C  BOUCLE SUR NDSM
C   ( NCGE,( X(I),Y(I),I=1,NCGE ),S11,S22,S33,S23,S13,S12 , II=1,NE )
C   ( X(I) , Y(I) , FX(I) , FY(I) , FZ(I) , I = 1 , NNOEU )
C  FIN BOUCLE
C ...................................................................
      DIMENSION M(*),XM(*),X(4),Y(4)
      DOUBLE PRECISION SIGMAW(6,6,*),CP0(3),DP0(3,3),DEFMAC(6,6),SS(6),
     &      CONMAC(6,6),FORC(6,3,NNOEU),DONNEE(9)
      REAL SIGMIC(6,6),SIJNJ(3),XY(2,NNOEU)
      COMMON/ALNOPO/NZNOPO(19)
      DIMENSION NVP(6)
      DATA NVP/1,6,2,5,4,3/
 1001 FORMAT(//,' ',78('*'),/,' |',25X,'CONTRAINTES MACROSCOPIQUES',25X,
     &       '|',/,' |  S(1,1) = ',D12.4,'    S(1,2) = ',D12.4,
     &    '    S(1,3) = ',D12.4,'   |',/,' |',24X,'   S(2,2) = ',D12.4,
     &       '    S(2,3) = ',D12.4,'   |',/,
     &       ' |',49X,'   S(3,3) = ',D12.4,'   |',/,' |',76('-'),'|')
 1002 FORMAT(' |',25X,'DEFORMATIONS MACROSCOPIQUES',24X,
     &       '|',/,' |  E(1,1) = ',D12.4,'    E(1,2) = ',D12.4,
     &    '    E(1,3) = ',D12.4,'   |',/,' |',24X,'   E(2,2) = ',D12.4,
     &       '    E(2,3) = ',D12.4,'   |',/,
     &       ' |',49X,'   E(3,3) = ',D12.4,'   |',/,' ',78('*'))
  300 FORMAT(/,' ',78('*'),/,' |',30X,'MICROCONTRAINTES',30X,'|',/,
     & ' | ELE ','| SD ','|   S11    ',
     &       '|    S22   ','|    S33   ','|    S23   ',
     &       '|    S13   ','|    S12   |',/,' |',76('-'),'|')
  301 FORMAT(' | ',I3,' |',I3,' |',G10.4,'|',G10.4,'|',G10.4,'|',
     &         G10.4,'|',G10.4,'|',G10.4,'|')
 2000 FORMAT(' ',78('*'),/,' |',29X,' FORCE D''INTERFACE',29X,'|',/,
     &   ' | NOEUD ','|     X       ',
     &       '|      Y      ','|     FX      ','|     FY      ',
     &       '|     FZ     |',/,' |',76('-'),'|')
 2001 FORMAT(' | ',I4,'  | ',G10.4,'  | ',G10.4,'  | ',G10.4,'  | ',
     &         G10.4,'  | ',G10.4,' |')
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,NCNOPO,IACNOP)
      IANOP2 = NZNOPO(9)
      IANOP4 = NZNOPO(15)
      IANOP5 = NZNOPO(18)
      NE     = M(IANOP2+4)
C      NOE    = M(IANOP2+14)
C --- TABLEAUX PARAMETRES DE CLNOPO ( LONGUEUR MAJOREE )
      LONG   = 50
      CALL READRE(2,'XCOO',IACOOR,LONG,M,NRET)
      CALL READRE(1,'POIN',IAPOIN,LONG,M,NRET)
      CALL READRE(1,'NOEU',IANOEU,LONG,M,NRET)
      CALL READRE(1,'NREF',IAREF,26,M,NRET)
      CALL TRUNIT(NFIC)
      CALL OUVRIS(NFIC,'SDVIS2','UNFORMATTED',0)
      REWIND(NFIC)
      WRITE(NFIC) NE,NNOEU
C   --   6 CONTRAINTES MACROSCOPIQUES ELEMENTAIRES = 100.
      CALL AZEROD(6,6,1,CONMAC)
      CALL AZEROD(6,6,1,DEFMAC)
      DO 50 NDSM = 1 , 6
        CONMAC(NDSM,NDSM) = 100.
        DEFMAC(1,NDSM) = 1./DONNEE(1)*( CONMAC(1,NDSM)-DONNEE(9)*
     &                   CONMAC(2,NDSM)-DONNEE(7)*CONMAC(3,NDSM) )
        DEFMAC(2,NDSM) = -DONNEE(9)/DONNEE(1)*CONMAC(1,NDSM)+1/DONNEE(2)
     &                 * (CONMAC(2,NDSM)-DONNEE(7)*CONMAC(3,NDSM))
        DEFMAC(3,NDSM) = -DONNEE(7)/DONNEE(1)*CONMAC(1,NDSM)-DONNEE(7) /
     &              DONNEE(2)*CONMAC(2,NDSM)+1./DONNEE(3)*CONMAC(3,NDSM)
        DEFMAC(4,NDSM) = CONMAC(4,NDSM) / DONNEE(4)
        DEFMAC(5,NDSM) = CONMAC(5,NDSM) / DONNEE(5)
        DEFMAC(6,NDSM) = CONMAC(6,NDSM) / DONNEE(6)
        IF(ABS(IMPRE) .GT. 1) THEN
          WRITE(IMPRIM,1001)CONMAC(1,NDSM),CONMAC(6,NDSM),CONMAC(5,NDSM)
     &                     ,CONMAC(2,NDSM),CONMAC(4,NDSM),CONMAC(3,NDSM)
          WRITE(IMPRIM,1002)DEFMAC(1,NDSM),DEFMAC(6,NDSM),DEFMAC(5,NDSM)
     &                     ,DEFMAC(2,NDSM),DEFMAC(4,NDSM),DEFMAC(3,NDSM)
        END IF
C        IF (ABS(IMPRE) .GT. 1)WRITE(IMPRIM,1001) (CONMAC(J,NDSM),J=1,6)
C        IF (ABS(IMPRE) .GT. 1)WRITE(IMPRIM,1002) (DEFMAC(J,NDSM),J=1,6)
        IA  = IANOP5
        IF (ABS(IMPRE) .GT. 1)WRITE(IMPRIM,300)
        DO 49 J = 1 , NE
C                                     KH
C ---     [ SIGMIC (U) ] = [ SIGMAW (W  )] * EPS ( U0(NDSM) )
C                 IJ               IJ           KH
          DO 48 K = 1 , 6
            SIGMIC(K,NDSM) = 0.
            DO 47 I = 1 , 6
              SIGMIC(K,NDSM)=SIGMIC(K,NDSM)+SIGMAW(I,K,J)*DEFMAC(I,NDSM)
 47         CONTINUE
 48       CONTINUE
C ---     ECRITURE DES RESULTATS SUR FICHIER 65
          IF(NDSM .EQ. 1) THEN
            CALL CLNOPO(M,M,IANOP2,IANOP4,IA,NCGE,NDSDE,NNO,M(IANOEU),
     +                  NPO,M(IAPOIN),XM(IACOOR),M(IAREF))
CC            IF (IMPRE .GT. 4) WRITE(IMPRIM, 1003) J,NDSDE
            DO 61 I1 = 1 , NPO
C ---         COORDONNEES DES POINTS
              X(I1) = XM(IACOOR + 2 * (I1 - 1) )
              Y(I1) = XM(IACOOR + 2 * (I1 - 1) + 1)
 61         CONTINUE
            WRITE (NFIC) NCGE,( X(I1),Y(I1),I1 = 1,NCGE ),
     &                  (SIGMIC(I,NDSM),I=1,6)
          ELSE
            WRITE (NFIC) (SIGMIC(I,NDSM),I=1,6)
          END IF
C ---     CALCUL DES CONTRAINTES PRINCIPALES ET DIRECTIONS PRINCIPALES
CC          DO 51 K = 1 , 6
CC            SS(K) = SIGMIC(NVP(K),NDSM)
CC 51       CONTINUE
CC          CALL VAM3DD(SS,CP0)
CC          CALL VPM3DD(SS,CP0,DP0)
CC          WRITE (NFIC) XG,YG,(SIGMIC(I,NDSM),I=1,6),(CP0(I),I=1,3),
CC     &              ((DP0(I,K),I=1,3),K=1,3)
C ---     IMPRESSION DES RESULTATS
          IF (IABS(IMPRE) .GE. 4) THEN
            WRITE(IMPRIM,301) J,NDSDE,( SIGMIC(I,NDSM),I=1,6 )
CC            WRITE(IMPRIM, 1004) ( SIGMIC(I,NDSM),I=1,6 )
CC            WRITE(IMPRIM, 1005) (I,CP0(I),I,(DP0(K,I),K=1,3),I=1,3)
          END IF
 49     CONTINUE
C                 KH
C ---  [ SIGMAW (W  )* N ] * EPS (U0)
C              IJ       J       KH
      IF (IMPRE .GT. 1) WRITE(IMPRIM, 2000)
      DO 20 I = 1 , NNOEU
        XP = XY(1,I)
        YP = XY(2,I)
        DO 25 J=1,3
          SIJNJ(J) = 0.
          DO 25 K=1,6
            SIJNJ(J) = SIJNJ(J) + FORC(K,J,I)*DEFMAC(K,NDSM)
 25     CONTINUE
        IF(NDSM .EQ. 1) THEN
          WRITE (NFIC) XP,YP,(SIJNJ(II),II=1,3)
        ELSE
          WRITE (NFIC) (SIJNJ(II),II=1,3)
        END IF
        IF (IMPRE .GT. 1) WRITE(IMPRIM, 2001) I,XP,YP,(SIJNJ(II),II=1,3)
 20   CONTINUE
 50   CONTINUE
      CLOSE(NFIC)
      RETURN
      END
