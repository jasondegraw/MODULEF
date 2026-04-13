      SUBROUTINE IMPR2D(M,DM,IRESIN,IFIBRE,DONNEE,LX,LY,A,B,N,CHOIX,
     &                  SF,S,NOE,NEL,IASTRE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IMPRESSIONS : DES DONNEES FOURNIES PAR L'UTILISATEUR
C                DU TENSEUR D'ELASTICITE HOMOGENEISE
C                DES MODULES DE COMPORTEMENT EQUIVALENTS SI ORTHITROPE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/TENRES/TRESIN(21)
      COMMON/TENFIB/TFIBRE(21)
      COMMON/TENCOM/TCOMPO(21)
      DOUBLE PRECISION TFIBRE,TRESIN,TCOMPO,TENSEL(6,6),S,SF,SR,TXRES,
     &                 DONNEE(9,2),LX,LY,A,B,N,DM(*),EPS
      CHARACTER*9 CHOIX
      INTEGER M(*) , IRESIN , IFIBRE
      SR    = S-SF
      TXRES = SR/S
C --- CALUL DES COEFFICIENTS HOMOGENEISES
      DO 1 I = 1 , 21
        TCOMPO(I) = ( TCOMPO(I) + SF*TFIBRE(I) + SR*TRESIN(I) ) / S
 1    CONTINUE
C ---  IMPRESSION DES DONNEES
 50   FORMAT(/,1X,76('*'),/,
     & ' *                FIBRES ALIGNEES PARALLELES A L AXE X3',21X,
     & '*',/,
     &        1X,'*',74X,'*')
 51   FORMAT(/,1X,76('*'),/,
     & ' *              FIBRES EN QUINCONCE PARALLELES A L AXE X3',19X,
     & '*',/,
     &        1X,'*',74X,'*')
 52   FORMAT(/,1X,76('*'),/,
     & ' *                    FIBRES PARALLELES A L AXE X3',26X,'*',/,
     &        1X,'*',74X,'*')
 53   FORMAT(
     & ' *                        N       N',41X,'*',/,
     & ' *                   ( X )   ( Y )                 A =  ',D14.8,
     &      6X,'*',/,
     & ' *  SECTION FIBRE :  (---) + (---) = 1  ;  AVEC :  B =  ',D14.8,
     &      6X,'*',/,
     & ' *                   ( A )   ( B )                 N =  ',D14.8,
     &      6X,'*',/,' *',74X,'*',/,
     &' *  ECARTEMENT DES FIBRES :  EN X = ',D10.4,'     EN Y = ',D10.4,
     &      8X,'*',/,' *',74X,'*')
 54   FORMAT(
     & ' *  NOMBRE D ELEMENTS = ',I4,'  NOMBRE DE NOEUDS = ',I4,
     & '  TAUX RESINE = ',F5.4,'  *',/,' *',74X,'*')
      IMPRIM = IINFO('I')
      IF(CHOIX .EQ. 'ALIGNEES ') THEN
        WRITE(IMPRIM,50)
        WRITE(IMPRIM,53) A,B,N,LX,LY
        WRITE(IMPRIM,54) NEL,NOE,TXRES
      ELSE IF(CHOIX .EQ. 'QUINCONCE') THEN
        WRITE(IMPRIM,51)
        WRITE(IMPRIM,53) A,B,N,LX,LY
        WRITE(IMPRIM,54) NEL,NOE,TXRES
      ELSE IF(CHOIX .EQ. 'CREATION ') THEN
        WRITE(IMPRIM,52)
        WRITE(IMPRIM,54) NEL,NOE,TXRES
      END IF
C ---  DONNEES RESINE
 6    FORMAT(1X,'*',74X,'*',/,1X,'*',' MODULE D YOUNG = '
     &       ,D14.6,3X,' COEFFICIENT POISSON = ',D14.6,'  *',/,
     &        1X,'*',74X,'*')
 5    FORMAT(1X,'*',74X,'*',/,
     &   1X,'*','  E1   =',D14.6,4X,' E2   =',D14.6,4X,' E3   =',D14.6,
     &    '  *',/,
     &   1X,'*','  G23  =',D14.6,4X,' G13  =',D14.6,4X,' G12  =',D14.6,
     &    '  *',/,
     &   1X,'*','  NU23 =',D14.6,4X,' NU13 =',D14.6,4X,' NU12 =',D14.6,
     &    '  *',/,
     &   1X,'*','  NU32 =',D14.6,4X,' NU31 =',D14.6,4X,' NU21 =',D14.6,
     &    '  *',/,
     &   1X,'*',74X,'*')
 10   FORMAT(' *',74('.'),'*',/,
     &   1X,'*',21X,'CARACTERISTIQUES RESINE ISOTROPE ',
     &        20X,'*')
 11   FORMAT(' *',74('.'),'*',/,
     &   1X,'*',19X,'CARACTERISTIQUES RESINE ORTHOTROPE ',
     &        20X,'*')
 12   FORMAT(' *',74('.'),'*',/,
     &   1X,'*',17X,'CARACTERISTIQUES RESINE INCOMPRESSIBLE ',
     &        18X,'*')
 13   FORMAT(' *',74('.'),'*',/,
     &   1X,'*',21X,'CARACTERISTIQUES FIBRE  ISOTROPE ',
     &        20X,'*')
 14   FORMAT(' *',74('.'),'*',/,
     &   1X,'*',19X,'CARACTERISTIQUES FIBRE  ORTHOTROPE ',
     &        20X,'*')
 15   FORMAT(1X,76('*'))
      IF (IRESIN .EQ. 1) THEN
        WRITE(IMPRIM,10)
        WRITE(IMPRIM,6) ( DONNEE(I,1),I=1,2 )
      ELSE IF (IRESIN .EQ. 2) THEN
        WRITE(IMPRIM,11)
        WRITE(IMPRIM,5) ( DONNEE(I,1),I=1,9 )
      ELSE IF (IRESIN .EQ. 3) THEN
        WRITE(IMPRIM,12)
        WRITE(IMPRIM,6) ( DONNEE(I,1),I=1,2 )
      END IF
C ---  DONNEES FIBRE
      IF (IFIBRE .EQ. 1) THEN
        WRITE(IMPRIM,13)
        WRITE(IMPRIM,6) ( DONNEE(I,2),I=1,2 )
      ELSE IF (IFIBRE .EQ. 2) THEN
        WRITE(IMPRIM,14)
        WRITE(IMPRIM,5) ( DONNEE(I,2),I=1,9 )
      END IF
      WRITE(IMPRIM,15)
C ---  IMPRESSION DES RESULTATS FIBRES UNIDIRECTIONNELLES // A X3
C      TENSEUR D ELASTICITE HOMOGENEISE
      WRITE(IMPRIM,100)
 100  FORMAT(/,1X,76('*'),/,1X,'*',21X,'TENSEUR D ELASTICITE ',
     &    'HOMOGENEISE',21X
     &    ,'*',/,1X,'*',74('.'),'*',/,1X,'*',5X,'1 1',9X,'2 2',
     &     9X,'3 3',9X,'2 3',9X,'1 3',9X,'1 2',6X,'*')
      WRITE(IMPRIM,101)( TCOMPO(I),I=1,21 )
 101  FORMAT(1X,'*',6E12.4,2X,'*',/,1X,'*',12X,5E12.4,2X,'*',/,
     &       1X,'*',24X,4E12.4,2X,'*',/,1X,'*',36X,3E12.4,2X,'*',/,
     &       1X,'*',48X,2E12.4,2X,'*',/,1X,'*',60X,1E12.4,2X,'*',/,
     &       1X,76('*'))
C --- INVERSION DU TENSEUR DU TENSEUR D ELASTICITE HOMOGENEISE
      II = 1
      DO 3 I = 1 , 6
        DO 2 J = I , 6
          TENSEL(I,J) = TCOMPO(II)
          TENSEL(J,I) = TENSEL(I,J)
          II = II + 1
 2      CONTINUE
 3    CONTINUE
      EPS = 1.D-16
      CALL INVERD(M,DM,TENSEL,6,IND,EPS)
      WRITE(IMPRIM,200)
 200  FORMAT(/,1X,76('*'),/,1X,'*',18X,'TENSEUR DES COMPLAISANCES',
     &      ' HOMOGENEISE ',18X,
     &     '*',/,1X,'*',74('.'),'*',/,1X,'*',5X,'1 1',9X,'2 2',
     &     9X,'3 3',9X,'2 3',9X,'1 3',9X,'1 2',6X,'*')
      WRITE(IMPRIM,101)(  (TENSEL(I,J),J=I,6 ) , I=1,6  )
C
C      IF( ABS(TENSEL(1,6)) .GE. 1.D-10) RETURN
      DONNEE(1,1)=1.D0/TENSEL(1,1)
      DONNEE(2,1)=1.D0/TENSEL(2,2)
      DONNEE(3,1)=1.D0/TENSEL(3,3)
      DONNEE(4,1)=1.D0/TENSEL(4,4)
      DONNEE(5,1)=1.D0/TENSEL(5,5)
      DONNEE(6,1)=1.D0/TENSEL(6,6)
      DONNEE(7,1)=-TENSEL(2,3)*DONNEE(2,1)
      DONNEE(8,1)=-TENSEL(1,3)*DONNEE(1,1)
      DONNEE(9,1)=-TENSEL(1,2)*DONNEE(1,1)
      DONNEE(1,2)=DONNEE(7,1)*DONNEE(3,1)/DONNEE(2,1)
      DONNEE(2,2)=DONNEE(8,1)*DONNEE(3,1)/DONNEE(1,1)
      DONNEE(3,2)=DONNEE(9,1)*DONNEE(2,1)/DONNEE(2,1)
 20   FORMAT(/,1X,76('*'),/,1X,'*',20X,'MODULES EQUIVALENTS',
     &       ' (FIBRES // X3) ',20X,'*',/,1X,'*',74('.'),'*')
      WRITE(IMPRIM,20)
      WRITE(IMPRIM,5) (DONNEE(I,1),I=1,9) , (DONNEE(I,2),I=1,3)
      WRITE(IMPRIM,15)
C --- FIBRES // X1 => PERMUTATION X -> Y ; Y -> Z ; Z -> X .
 21   FORMAT(/,1X,76('*'),/,1X,'*',20X,'MODULES EQUIVALENTS',
     &       ' (FIBRES // X1) ',20X,'*',/,1X,'*',74('.'),'*')
      WRITE(IMPRIM,21)
      WRITE(IMPRIM,5) DONNEE(3,1),DONNEE(1,1),DONNEE(2,1),
     &                DONNEE(6,1),DONNEE(4,1),DONNEE(5,1),
     &                DONNEE(9,1),DONNEE(1,2),DONNEE(2,2),
     &                DONNEE(3,2),DONNEE(7,1),DONNEE(8,1)
      WRITE(IMPRIM,15)
      RETURN
      END
