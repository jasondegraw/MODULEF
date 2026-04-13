      SUBROUTINE COBMIX(M,XM,MPL4,NOEFF,NTYN7,NBFR,NOFR,NTATYP,
     +                  NTY,VAL,DVAL,CVAL,LB3,LB4,MBDC3,BDC4,
     +                  DBDC4,CBDC4,NDIM,ICONST,NZMAIL,FONINT,
     +                  VALCLR,VALCLD,VALCLC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  COBD11 : CONSTRUIRE LES TABLEAUX BDC3 ET BDC4  POUR LES ELEMNTS
C  ------     FINIS MIXTES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  -----------
C  MPL4       : TABLEAU DE LA S.D.MPLR
C  NOEFF      : NOMBRE DE NOEUDS REFERENCES
C  NTYN7      : TABLEAU DES TYPES DE NOEUDS
C  NBFR       : NOMBRE DE NUMEROS DE REFERENCE UTILISES
C  NOFR       : TABLEAU NOFR(NBFR,3)
C  NTATYP     : TABLEAU DE DIMENSION (NBFR,NTYNOE+2) OU:
C               NTATYP(I,1):NOMBRE DE TYPES DE NOEUDS QUI
C                           CONTIENNENT L'INCONNUE I
C               NTATYP(I,2):NUMERO DU MNEMONIQUE QUI CORRESPOND
C                           A NOFR(I,3)
C               NTATYP(I,3)-NTATYP(I,NTYNOE+2) LES TYPES DE NOEUDS
C  NTY        : TYPE DES VALEURS A BLOQUER
C  VAL,DVAL,
C  CVAL       : LE TABLEAU DES VALEURS A BLOQUER
C  LB3,LB4    : LES LONGUEURS DES TABLEAUX BDCL3,BDCL4
C  MBDC3      : LE TABLEAU BDCL3
C  BDC4       : LE TABLEAU BDC4 EN SIMPLE PRECISION
C  DBDC4      : LE TABLEAU BDC4 EN DOUBLE PRECISION
C  CBDC4      : LE TABLEAU BDC4 EN COMPLEX SIMPLE PRECISION
C  NZMAIL(3,*): NOM ADRESSE LONGUEUR DES TABLEAUX DE LA S.D MAIL
C
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER      INRIA AVRIL 88
C  ...................................................................
      DOUBLE PRECISION DIST,DVAL,DBDC4,VALCLD
      COMPLEX CVAL,VALCLC
      LOGICAL FONINT
      EXTERNAL VALCLR,VALCLD,VALCLC
      DIMENSION  MPL4(NOEFF,2),NTYN7(*),NOFR(NBFR,*),NTATYP(NBFR,*),
     +           VAL(*),DVAL(*),CVAL(*),MBDC3(*),BDC4(*),DBDC4(*),
     +           CBDC4(*),NZMAIL(3,*),SENS(10)
      DIMENSION M(*),XM(*),NUSOLO(10),XX(10),
     +  YY(10),ZZ(10),XD(10),YD(10),ZD(10),XXX(10),YYY(10),ZZZ(10),
     +  IET(3,4),IEH(4,6)
      DATA IET/1,3,2,1,4,3,1,2,4,2,3,4/
      DATA IEH/1,4,3,2,1,5,8,4,1,2,6,5,5,6,7,8,2,3,7,6,3,4,8,7/
C    DETERMINATION DU TYPE DE L'ELEMENT : TRAITEMENT PARTICULIER SI
C           L'ELEMENT EST MIXTE
C
  100 FORMAT(' ** ERREUR COBMIX : LE NOMBRE DE POINT ',I6,' N''EST PAS',
     +       ' COMFORME AVEC L''ELEMENT')
  110 FORMAT(' ** ERREUR COBMIX : CODE GEOMETRIQUE NCGE = ',I6,
     +       ' EST INCONNU OU NON CONFORME')
      IMPRIM = IINFO('I')
      IAMAI3 = NZMAIL(2,4)
      IAMAIL = NZMAIL(2,22)
      NE     = M(IAMAI3 )
      LB3SAV = LB3
      DO 1 I=1,NOEFF
C
C        RECHERCHE SUR LE NUMERO DE REFERENCE
C        ------------------------------------
         NREF   = MPL4(I,2)
         NONOEU = MPL4(I,1)
         DO 2 J=1,NBFR
            IF ( NREF .NE. NOFR(J,1) ) GO TO 2
            NTYNE = NTYN7(NONOEU)
C
C             LE NOEUD A UN NUMERO DE REFERENCE QUI INTERESSE
C             RECHERCHE SUR LE TYPE
C             ---------------------
            NBNOE = NTATYP(J,1)
            DO 3 K=1,NBNOE
               IF ( NTYNE .NE. NTATYP(J,2*K+1) ) GO TO 3
               KK = K
               GO TO 4
    3       CONTINUE
            GO TO 2
    4       CONTINUE
C           CODAGE PROVISOIRE DE LA REFERENCE   DANS MBDC3(1) = 1
C            A L'ORIGINE
C
            MBDC3(LB3+1) = J
            MBDC3(LB3+2) = NONOEU
            MBDC3(LB3+3) = NTATYP(J,2*KK)
            LB3 = LB3 + 3
    2  CONTINUE
    1 CONTINUE
      NBNOEU = (LB3 - LB3SAV)/3
      CALL READRE(1,'MIXT',IAMIXT,NBNOEU,M,IRET)
      DO 50 II = 0 , NBNOEU-1
         M(IAMIXT + II) = 0
   50 CONTINUE
      IF (ICONST .EQ. 1) THEN
         IND = 1
      ELSE
         IND = 1 + NDIM
      ENDIF
      CALL READRE(1,'MIX1',IAVAL,IND*NBNOEU,M,IRET)
C
C     RECHERCHE DES SOMMETS ENCADRANT LES NOEUDS AFIN DE CALCULER
C     LA LONGUEUR DE L'ARETE LE SIGNE ET LES COORDONNEES DES NOEUDS
C     SI VALEUR DONNEE PAR FONCTION
C
C   PRESENCE D'ELEMENTS FINIS MIXTES
C
C       BALAYAGE DES ELEMENTS AFIN DE STOKER
C
      LONG1 = 300
      CALL READRE(1,':MIX',IAMIX,LONG1,M,NNN)
      IA = IAMAIL
      IANONO = IAMIX
      IANOPO = IANONO + 50
      IACOO  = IANOPO + 30
      IANREF  = IACOO + 3*10
      DO 20 I = 1 , NE
        CALL CLMAIL(M,M,IA,NTYE,NDSDE,NNO,M(IANONO),NPO,M(IANOPO),
     +                  XM(IACOO),M(IANREF),NCGE)
        DO 30 J = 1 , NNO
          DO 31 K = 1 , NBNOEU
            NONOEU = MBDC3(LB3SAV +  3*(K-1) + 2)
            IF (  NONOEU .EQ. M(IANONO + J - 1) .AND.
     +               M(IAMIXT + K -1 ) .EQ. 0) THEN
              M(IAMIXT + K - 1) = 1
              ICOMP = IAVAL + IND*(K-1)
C
C           ON A RETROUVER UN NOEUD
             IF (NDIM .EQ. 2) THEN
C           CALCUL DE LA LONGUEUR DE L'ARETE
C
               IF (NNO .LE. 4) THEN
C
C       CAS D'ELEMENT MT10 OU MQ10
                  KK  = J
                  KK1 = J + 1
                  IF (KK .EQ. NPO ) KK1 = 1
                ELSE IF (NNO .GT. 4 .AND. NNO .LT. 9) THEN
C
C          DEUX POINTS PAR ARETES  ELEMENT MT21 MQ21
                  KK  = (J + 1) / 2
                  KK1 = KK + 1
                  IF (KK .EQ. NPO ) KK1 = 1
                ELSE
                  WRITE(IMPRIM,100) NNO
                  CALL ARRET(100)
                ENDIF
                XX(1) = XM(IACOO + 2*(KK-1))
                YY(1) = XM(IACOO + 2*(KK-1) + 1)
                XX(2) = XM(IACOO + 2*(KK1-1))
                YY(2) = XM(IACOO + 2*(KK1-1) + 1)
                XX1   = XX(2) - XX(1)
                YY1   = YY(2) - YY(1)
                SENS(1)  = ISIGNO(XX1,YY1,ZZ)
                DIST  = (XX1*XX1 + YY1*YY1)**.5
                XM(ICOMP)  = DIST * SENS(1)
                IF (ICONST .NE. 1) THEN
C
C                 CAS NON CONSTANT IL FAUT CALCULER LES COORDONNEES DU
C                 NOEUD
                  IF (NNO .LE. 4) THEN
                     XM(ICOMP+1) = (XX(1)+XX(2))/2
                     XM(ICOMP+2) = (YY(1)+YY(2))/2
                  ELSE
                     IF ( MOD(J,2) .EQ. 1) THEN
                       COEF = 0.2113249
                     ELSE
                       COEF = 0.7886751
                     ENDIF
                     XM(ICOMP+1) = XX(1)+ COEF*XX1
                     XM(ICOMP+2) = YY(1)+ COEF*YY1
                   ENDIF
                 ENDIF
              ELSE
C
C             NDIM = 3
                 IF (NCGE .EQ. 5) THEN
                    DO 22 II = 1 , 3
                      XX(II) = XM(IACOO +3*( IET(II,J)-1))
                      YY(II) = XM(IACOO +3*( IET(II,J)-1) +1)
                      ZZ(II) = XM(IACOO +3*( IET(II,J)-1) +2)
   22               CONTINUE
C
C          CALCUL DE LA SURFACE DU TRIANGLE
C
                    IF (ICONST .NE. 1) THEN
                      XM(ICOMP+1) = (XX(1)+XX(2)+XX(3))/3
                      XM(ICOMP+2) = (YY(1)+YY(2)+YY(3))/3
                      XM(ICOMP+3) = (ZZ(1)+ZZ(2)+ZZ(3))/3
                    ENDIF
                    A = SQRT((XX(1)- XX(2))**2 + (YY(1) -YY(2)) **2
     +                  + (ZZ(1) -ZZ(2)) **2)
                    B = SQRT((XX(3)- XX(2))**2 + (YY(3) -YY(2)) **2
     +                  + (ZZ(3) -ZZ(2)) **2)
                    C = SQRT((XX(1)- XX(3))**2 + (YY(1) -YY(3)) **2
     +                  + (ZZ(1) -ZZ(3)) **2)
                    PO = (A + B + C)/2
                    DO 29 II = 1 , 4
                      XX(II) = XM(IACOO +3*(II -1))
                      YY(II) = XM(IACOO +3*(II -1) +1)
                      ZZ(II) = XM(IACOO +3*(II -1) +2)
   29               CONTINUE
C
                    CALL SGNTET(XX,YY,ZZ,XXX,YYY,ZZZ,XD,YD,ZD,SENS)
                    XM(ICOMP) = SQRT(PO*(PO-A)*(PO-B)*(PO-C)) * SENS(J)
                  ELSE IF (NCGE .EQ. 7) THEN
                    DO 23 II = 1 , 4
                      XX(II) = XM(IACOO +3*( IEH(II,J)-1))
                      YY(II) = XM(IACOO +3*( IEH(II,J)-1) +1)
                      ZZ(II) = XM(IACOO +3*( IEH(II,J)-1) +2)
   23               CONTINUE
C
C       SURFACE DU QUADRILATERE
C
                   IF (ICONST .NE. 1) THEN
                      XM(ICOMP+1) = (XX(1)+XX(2)+XX(3)+XX(4))/4
                      XM(ICOMP+2) = (YY(1)+YY(2)+YY(3)+XX(4))/4
                      XM(ICOMP+3) = (ZZ(1)+ZZ(2)+ZZ(3)+XX(4))/4
                   ENDIF
                    A = SQRT((XX(1)- XX(2))**2 + (YY(1) -YY(2)) **2
     +                  + (ZZ(1) -ZZ(2)) **2)
                    B = SQRT((XX(3)- XX(2))**2 + (YY(3) -YY(2)) **2
     +                  + (ZZ(3) -ZZ(2)) **2)
                    C = SQRT((XX(4)- XX(3))**2 + (YY(4) -YY(3)) **2
     +                  + (ZZ(4) -ZZ(3)) **2)
                    D = SQRT((XX(1)- XX(4))**2 + (YY(1) -YY(4)) **2
     +                  + (ZZ(1) -ZZ(4)) **2)
                    PO = (A + B + C + D)/2
                    S = SQRT(PO*(PO-A)*(PO-B)*(PO-C)*(PO-D))
                    DO 28 II = 1 , 8
                      XX(II) = XM(IACOO +3*(II -1 ))
                      YY(II) = XM(IACOO +3*(II -1) +1)
                      ZZ(II) = XM(IACOO +3*(II -1) +2)
   28               CONTINUE
                    CALL SGNHEX(XX,YY,ZZ,XXX,SENS)
                    XM(ICOMP) = S*SENS(J)
                 ENDIF
               ENDIF
            ENDIF
   31      CONTINUE
   30    CONTINUE
   20 CONTINUE
C
C      AFFECTATION DE LA VALEUR AU TABLEAU BDC4
      IF (NTY .EQ. 2) THEN
         DO 25 I =  1 , NBNOEU
            J  = MBDC3(3*(I-1) +1)
            IF ( ICONST .EQ. 1 ) THEN
               BDC4(LB4+1) = VAL(J)*XM(IAVAL + IND*(I-1))
            ELSE
                IK = IAVAL + IND*(I-1)
                Z = 0.
                IF (NDIM .EQ. 3) Z = XM(IK+3)
                IF (FONINT) THEN
                 BDC4(LB4+1) = VALCL1(M,J,XM(IK+1),XM(IK+2),Z) *XM(IK)
                ELSE
                 BDC4(LB4+1) = VALCLR(J,XM(IK+1),XM(IK+2),Z) *XM(IK)
                ENDIF
             END IF
             LB4 = LB4 + 1
   25    CONTINUE
      ELSE IF ( NTY .EQ. 5 ) THEN
          DO 26 I =  1 , NBNOEU
            J  = MBDC3(3*(I-1) +1)
            IF ( ICONST .EQ. 1 ) THEN
               DBDC4(LB4+1) = DVAL(J)*XM(IAVAL + IND*(I-1))
            ELSE
                IK = IAVAL + IND*(I-1)
                Z = 0.
                IF (NDIM .EQ. 3) Z = XM(IK+3)
                IF (FONINT) THEN
                 DBDC4(LB4+1) = VALCL1(M,J,XM(IK+1),XM(IK+2),Z) *XM(IK)
                ELSE
                 DBDC4(LB4+1) = VALCLD(J,XM(IK+1),XM(IK+2),Z) *XM(IK)
                ENDIF
             END IF
             LB4 = LB4 + 1
   26    CONTINUE
      ELSE IF ( NTY .EQ. 6 ) THEN
          DO 27 I =  1 , NBNOEU
            J  = MBDC3(3*(I-1) +1)
            IF ( ICONST .EQ. 1 ) THEN
               CBDC4(LB4+1) = CVAL(J)*XM(IAVAL + IND*(I-1))
            ELSE
                IK = IAVAL + IND*(I-1)
                Z = 0.
                IF (NDIM .EQ. 3) Z = XM(IK+3)
                IF (FONINT) THEN
                 CBDC4(LB4+1) = VALCL1(M,J,XM(IK+1),XM(IK+2),Z) *XM(IK)
                ELSE
                 CBDC4(LB4+1) = VALCLC(J,XM(IK+1),XM(IK+2),Z) *XM(IK)
                ENDIF
             END IF
             LB4 = LB4 + 1
 27       CONTINUE
      END IF
C      REMISE A 1 DU PREMIER INDICE DE MBDC3
      DO 32 I = 1 , 3*NBNOEU,3
        MBDC3(I) = 1
 32   CONTINUE
      CALL TUER('MIXT',M)
      CALL TUER('MIX1',M)
      CALL TUER(':MIX',M)
      IF ((NTY.EQ.5).OR.(NTY.EQ.6)) LB4 = 2*LB4
      END
