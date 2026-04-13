      SUBROUTINE GETHEL(M,NOMMAT,ISOTRO,NREFIN,NFOUT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LE TENSEUR D'ELASTICITE D'UN MATERIAU ( DONNEES POUR
C  ---   COFORC ET COMILI THERMIQUE ET ELASTIQUE.)
C  IN  : NOMMAT = NOM DU MATERIAU : FIBRE OU RESINE
C  --    ISOTRO (=1 ISOTROPE); (=2 ORTHO); (=3 INCOMPRESSIB)
C        NREFIN : NUMERO REFERENCE INTERFACE FIBRE-RESINE
C        NFOUT : ETIQUETTE FICHIER CONTENANT LES DONNEES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. HASSIM INRIA
C ......................................................................
      CHARACTER*6 NOMMAT
      DOUBLE PRECISION E1,E2,E3,G23,G13,G12,NU23,NU13,NU12,MU,YOUNG,
     &                 POISON,AS(6),DLAM(3)
      DOUBLE PRECISION TENSEL(6,6),DEFPLA(3,3),EPS
      INTEGER M(*)
C
      EPS = 1.D-15
      IMP = IINFO('I')
 1    CONTINUE
      IF (ISOTRO .EQ. 1 .OR. ISOTRO .EQ. 3) THEN
        IF (ISOTRO .EQ. 1) THEN
C ---     MATERIAU  ISOTROPE COMPRESSIBLE
          WRITE(IMP,*)'-> E , NU = ? (YOUNG, POISSON ',NOMMAT,')'
          CALL LIBRDP(YOUNG)
          CALL LIBRDP(POISON)
        ELSE IF(ISOTRO .EQ. 3 .AND. NOMMAT .EQ. 'RESINE') THEN
C ---     RESINE ISOTROPE INCOMPRESSIBLE
      WRITE(IMP,*)'-> E , NU = ? (YOUNG, POISSON ',NOMMAT,' INCOMPRES.)'
          CALL LIBRDP(YOUNG)
          CALL LIBRDP(POISON)
          IF (POISON .EQ. .5) POISON = .4999999
        END IF
        MU = YOUNG/(2.*(1.+POISON))
        E1  = YOUNG
        E2  = YOUNG
        E3  = YOUNG
        G12 = MU
        G13 = MU
        G23 = MU
        NU12 = POISON
        NU13 = POISON
        NU23 = POISON
      ELSE IF(ISOTRO .EQ. 2) THEN
C --- MATERIAU ORTHOTROPE
        WRITE(IMP,*)'-> E1, E2, E3 = ? (',NOMMAT,' ORTHOTROPE // A X3)'
        CALL LIBRDP(E1)
        CALL LIBRDP(E2)
        CALL LIBRDP(E3)
        WRITE(IMP,*)'-> G23, G13, G12 = ? (',NOMMAT,' ORTHO. // X3)'
        CALL LIBRDP(G23)
        CALL LIBRDP(G13)
        CALL LIBRDP(G12)
        WRITE(IMP,*)'-> NU23, NU13, NU12 = ? (',NOMMAT,' ORTHO. // X3)'
        CALL LIBRDP(NU23)
        CALL LIBRDP(NU13)
        CALL LIBRDP(NU12)
      END IF
C --- TENSEUR DES COMPLAISANCES ( SOUPLESSE )
      CALL AZEROD(6,6,1,TENSEL)
      TENSEL(1,1) = 1.D0 / E1
      TENSEL(1,2) = -NU12 / E1
      TENSEL(2,1) = TENSEL(1,2)
      TENSEL(1,3) = -NU13 / E1
      TENSEL(3,1) = TENSEL(1,3)
      TENSEL(2,2) = 1.D0 / E2
      TENSEL(2,3) = -NU23 / E2
      TENSEL(3,2) = TENSEL(2,3)
      TENSEL(3,3) = 1.D0 / E3
      TENSEL(4,4) = 1.D0 / G23
      TENSEL(5,5) = 1.D0 / G13
      TENSEL(6,6) = 1.D0 / G12
C --- CALCUL DES VALEURS PROPRES (ELLIPTICITE)
      AS(1) = TENSEL(1,1)
      AS(2) = TENSEL(2,1)
      AS(3) = TENSEL(2,2)
      AS(4) = TENSEL(3,1)
      AS(5) = TENSEL(3,2)
      AS(6) = TENSEL(3,3)
      CALL VAM3DD(AS,DLAM,IRES)
      IF(IRES .NE. 0) THEN
         WRITE(IMP,*)' GETHEL : VALEUR PROPRE COMPLEXE'
         STOP
      END IF
      IF (DLAM(1).LE.EPS .OR. DLAM(2).LE.EPS .OR. DLAM(3).LE.EPS) THEN
        WRITE(IMP,*)'***  UNE DES VALEURS PROPRES EST NEGATIVE  ***'
        WRITE(IMP,*)'***  OU NULLE    ==>  REVOYEZ VOS DONNEES  ***'
        GO TO 1
      END IF
C --- INVERSION DU TENSEUR DES COMPLAISANCES
      CALL INVERD(M,M,TENSEL,6,IND,EPS)
      IF (IND .EQ. 1) THEN
        STOP 'SUBROUTINE INVERD : PIVOT NUL'
      END IF
C  ---- DEFORMATIONS PLANES // AXE X3 ( EPSI(13)=EPSI(23)=EPSI(33)=0 )
      CALL AZEROD(3,3,1,DEFPLA)
      DEFPLA(1,1) = 1./E1 - NU13/E1 * NU13*E3/E1
      DEFPLA(1,2) = -NU12/E1 - NU13/E1 * NU23*E3/E2
      DEFPLA(1,3) = 0.
      DEFPLA(2,2) = 1./E2 - NU23/E2 * NU23*E3/E2
      DEFPLA(2,3) = 0.
      DEFPLA(3,3) = 1./G12
      DEFPLA(2,1) = DEFPLA(1,2)
      DEFPLA(3,1) = DEFPLA(1,3)
      DEFPLA(3,2) = DEFPLA(2,3)
      CALL INVERD(M,M,DEFPLA,3,IND,EPS)
C ---  IMPRESSION SUR FICHIER DE DONNEES 'DATA' NFOUT
 4    CONTINUE
C --- RESINE
      IF(NOMMAT .EQ. 'RESINE') THEN
        WRITE(NFOUT,*)'!NREFIN=',NREFIN
        WRITE(NFOUT,*)'$ CARACTERITIQUES RESINE POUR IMPRESSION (RESU $'
        WRITE(NFOUT,*)ISOTRO,' $ 1: ISO; 2: ORTHO; 3: INCOMPRESSIBLE $'
        IF(ISOTRO .EQ. 1 .OR. ISOTRO .EQ. 3) THEN
          WRITE(NFOUT,*) YOUNG,POISON,'  $ YOUNG POISSON $'
        ELSE IF(ISOTRO .EQ. 2) THEN
          WRITE(NFOUT,*) E1  ,E2  ,E3  ,'  $ E1  , E2  , E3   $'
          WRITE(NFOUT,*) G23 ,G13 ,G12 ,'  $ G23 , G13 , G12  $'
          WRITE(NFOUT,*) NU23,NU13,NU12,'  $ NU23, NU13, NU12 $'
        END IF
        WRITE(NFOUT,1000) ( (TENSEL(I,J),J=I,6),I=1,6 )
 1000 FORMAT('!C1111R=',D14.7,T25,'!C1122R=',D14.7,T50,'!C1133R=',D14.7,
     &     /,'!C1123R=',D14.7,T25,'!C1113R=',D14.7,T50,'!C1112R=',D14.7,
     &     /,'!C2222R=',D14.7,T25,'!C2233R=',D14.7,T50,'!C2223R=',D14.7,
     &     /,'!C2213R=',D14.7,T25,'!C2212R=',D14.7,T50,'!C3333R=',D14.7,
     &     /,'!C3323R=',D14.7,T25,'!C3313R=',D14.7,T50,'!C3312R=',D14.7,
     &     /,'!C2323R=',D14.7,T25,'!C2313R=',D14.7,T50,'!C2312R=',D14.7,
     &     /,'!C1313R=',D14.7,T25,'!C1312R=',D14.7,T50,'!C1212R=',D14.7)
        WRITE(NFOUT,1001)
 1001 FORMAT('$ VALEURS LUES PAR RESU POUR REMPLIR LE COMMON ASSOCIE $',
     &     /,'  C1111R  C1122R  C1133R  C1123R  C1113R  C1112R',
     &     /,'          C2222R  C2233R  C2223R  C2213R  C2212R',
     &     /,'                  C3333R  C3323R  C3313R  C3312R',
     &     /,'                          C2323R  C2313R  C2312R',
     &     /,'                                  C1313R  C1312R',
     &     /,'                                          C1212R')
        IF(ISOTRO .EQ. 3) THEN
          WRITE(NFOUT,*)'!YOUNG=',YOUNG
          WRITE(NFOUT,*)'!POISON=',POISON
        ELSE
          WRITE(NFOUT,1002) DEFPLA(1,1),DEFPLA(1,2),DEFPLA(2,2),
     &                       DEFPLA(3,3)
 1002     FORMAT('!E1R=',D14.7,T21,'!E2R=',D14.7,T42,'!E3R=',D14.7,/,
     &           '!E6R=',D14.7)
        END IF
      ELSE IF(NOMMAT .EQ. 'FIBRE ') THEN
C --- FIBRE
        WRITE(NFOUT,*)'$ CARACTERITIQUES FIBRE POUR IMPRESSION (RESU) $'
        WRITE(NFOUT,*)ISOTRO,' $ 1: ISO; 2: ORTHO  $'
        IF(ISOTRO .EQ. 1) THEN
          WRITE(NFOUT,*) YOUNG,POISON,'  $ YOUNG POISSON $'
        ELSE IF(ISOTRO .EQ. 2) THEN
          WRITE(NFOUT,*) E1  ,E2  ,E3  ,'  $ E1  , E2  , E3   $'
          WRITE(NFOUT,*) G23 ,G13 ,G12 ,'  $ G23 , G13 , G12  $'
          WRITE(NFOUT,*) NU23,NU13,NU12,'  $ NU23, NU13, NU12 $'
        END IF
        WRITE(NFOUT,2000) ( (TENSEL(I,J),J=I,6),I=1,6 )
 2000 FORMAT('!C1111F=',D14.7,T25,'!C1122F=',D14.7,T50,'!C1133F=',D14.7,
     &     /,'!C1123F=',D14.7,T25,'!C1113F=',D14.7,T50,'!C1112F=',D14.7,
     &     /,'!C2222F=',D14.7,T25,'!C2233F=',D14.7,T50,'!C2223F=',D14.7,
     &     /,'!C2213F=',D14.7,T25,'!C2212F=',D14.7,T50,'!C3333F=',D14.7,
     &     /,'!C3323F=',D14.7,T25,'!C3313F=',D14.7,T50,'!C3312F=',D14.7,
     &     /,'!C2323F=',D14.7,T25,'!C2313F=',D14.7,T50,'!C2312F=',D14.7,
     &     /,'!C1313F=',D14.7,T25,'!C1312F=',D14.7,T50,'!C1212F=',D14.7)
        WRITE(NFOUT,2001)
 2001 FORMAT('$ VALEURS LUES PAR RESU POUR REMPLIR LE COMMON ASSOCIE $',
     &     /,'  C1111F  C1122F  C1133F  C1123F  C1113F  C1112F',
     &     /,'          C2222F  C2233F  C2223F  C2213F  C2212F',
     &     /,'                  C3333F  C3323F  C3313F  C3312F',
     &     /,'                          C2323F  C2313F  C2312F',
     &     /,'                                  C1313F  C1312F',
     &     /,'                                          C1212F')
        WRITE(NFOUT,2002) DEFPLA(1,1),DEFPLA(1,2),DEFPLA(2,2),
     &                    DEFPLA(3,3)
 2002   FORMAT('!E1F=',D14.7,T21,'!E2F=',D14.7,T42,'!E3F=',D14.7,/,
     &         '!E6F=',D14.7)
      END IF
      RETURN
      END
