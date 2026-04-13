      SUBROUTINE CNVA3G(M,XM,NFDATA,DETAIL,ILIST,NOMCLE,ICONT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOP3
C  ---    MOT CLE : 'TRAN' 'ROTA' 'SYMD' 'DILA' 'RECO' 'NUME'
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE   INRIA 1985
C  ...................................................................
      CHARACTER*68 TEXTE,OUINON*4
      LOGICAL ITEST,ISORT,ICONT,DETAIL
      DIMENSION M(*),XM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
C   DONNEES COMMUNES
C   ----------------
      IRECO = 0
      IF ( NOMCLE .NE. 6 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1000)
      ELSE
         IF ( DETAIL ) WRITE (IMPRIM,1010)
      END IF
      WRITE (IMPRIM,1005)
      CALL LECTU3(1,IMPRE,NIVO1,NIVO2)
      IF ( NOMCLE .NE. 6 ) THEN
         IBACK = IBACK + 1
         WRITE(NFDATA, 2000) IMPRE,NIVO1,NIVO2
      END IF
C
C   CHANGEMENT DE NUMERO
C   --------------------
      IF ( NOMCLE .EQ. 6 ) GO TO 7
    1 IF ( DETAIL ) WRITE (IMPRIM,1020)
      WRITE (IMPRIM,1025)
      CALL LECTU2(1,N2,N1)
      IBACK = IBACK + 1
      WRITE(NFDATA,2020) N2,N1
      IF ( N2 .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1040)
         DO 5 J1 = 1,N2
            WRITE (IMPRIM,1045)
            CALL LECTU2(1,NOLD,NNEW)
            IBACK = IBACK + 1
    5    WRITE(NFDATA,2040) NOLD,NNEW
      END IF
      IF ( N1 .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1030)
         DO 3 J1 = 1,N1
            WRITE (IMPRIM,1035)
            CALL LECTU2(1,NOLD,NNEW)
            IBACK = IBACK + 1
    3    WRITE(NFDATA, 2030) NOLD,NNEW
      END IF
    7 CONTINUE
      IF ( ILIST .EQ. 3 ) RETURN
      IF ( IRECO .EQ. 1 ) RETURN
C
C   MODIFICATIONS GEOMETRIQUES
C   --------------------------
      IF ( NOMCLE .EQ. 1) THEN
C     ---  TRANSLATION  ---
         IF ( DETAIL ) WRITE (IMPRIM,1050)
         WRITE (IMPRIM,1055)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         CALL LIBRSP(ZZ)
         IBACK = IBACK + 1
         WRITE(NFDATA,2050) XX,YY,ZZ
      END IF
      IF ( NOMCLE .EQ. 2 ) THEN
C     ---  ROTATION  ---
         IF ( DETAIL ) WRITE (IMPRIM,1060)
         WRITE (IMPRIM,1065)
         CALL LIBRSP(TETA)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         CALL LIBRSP(ZZ)
         CALL LIBRSP(VX)
         CALL LIBRSP(VY)
         CALL LIBRSP(VZ)
         IBACK = IBACK + 2
         WRITE(NFDATA,2060) VX,VY,VZ,TETA,XX,YY,ZZ
      END IF
      IF ( NOMCLE .EQ. 3  .OR.  NOMCLE .EQ. 4 ) THEN
C      ---  SYMETRIE  ---
         IF ( DETAIL ) WRITE (IMPRIM,1070)
         WRITE (IMPRIM,1075)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         CALL LIBRSP(ZZ)
         CALL LIBRSP(WW)
         IBACK = IBACK + 1
         WRITE(NFDATA,2070) XX,YY,ZZ,WW
      END IF
      IF ( NOMCLE .EQ. 5 ) THEN
C     ---  DILATATION  ---
         IF ( DETAIL ) WRITE (IMPRIM,1080)
         WRITE (IMPRIM,1085)
         CALL LIBRSP(DILX)
         CALL LIBRSP(DILY)
         CALL LIBRSP(DILZ)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         CALL LIBRSP(ZZ)
         IBACK = IBACK + 2
         WRITE(NFDATA,2080) DILX,DILY,DILZ,XX,YY,ZZ
      END IF
      IF ( NOMCLE .EQ. 6 ) THEN
C     ---  RECOLLEMENT  ---
         IF ( DETAIL ) WRITE (IMPRIM,1090)
         WRITE (IMPRIM,1095)
         CALL LIBENT(NIVO3)
         CALL LIBRSP(EPS)
         CALL LIBENT(IOPT)
         IBACK = IBACK + 1
         WRITE(NFDATA,2090) IMPRE,NIVO1,NIVO2,NIVO3,EPS,IOPT
         IRECO = 1
         GO TO 1
      END IF
C
C1000 FORMAT(' PRINT PARAMETER                        (I)  IMPRE'/      #GB
C    +       ' LEVEL OF INITIAL MESH                  (I)  NIVEA1'/     #GB
C    +       ' LEVEL OF RESULTING MESH                (I)  NIVEA2')     #GB
C1005 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?')                              #GB
C1010 FORMAT(' PRINT PARAMETER                        (I)  IMPRE'/      #GB
C    +       ' LEVEL OF MESH ONE                      (I)  NIVEA1'/     #GB
C    +       ' LEVEL OF MESH TWO                      (I)  NIVEA2')     #GB
C2000 FORMAT(3I6,T61,'$ IMPRE NIVEA1 NIVEA2 ')                          #GB
C1020 FORMAT(' NUMBER OF NEW REFERENCE NUMBERS        (I)  NBNNF '      #GB
C    +      /' NUMBER OF NEW SUB-DOMAIN NUMBERS       (I)  NBNNSD')     #GB
C1025 FORMAT(' --  NBNNF NBNNSD ?')                                     #GB
C2020 FORMAT(2I6,T61,'$ NBNNF NBNNSD')                                  #GB
C1030 FORMAT(' PER SUB-DOMAIN TO MODIFY : '/                            #GB
C    +       ' SUB-DOMAIN NUMBER PREVIOUSLY           (I)  L' /         #GB
C    +       ' NEW NUMBER TO ASSIGN                   (I)  NNDSD(L)')   #GB
C1035 FORMAT(' --  L NNDSD(L) ?')                                       #GB
C2030 FORMAT(2I6,T61,'$ L NNDSD(L)')                                    #GB
C1040 FORMAT(' PER REFERENCE TO MODIFY : '/                             #GB
C    +       ' REFERENCE NUMBER PREVIOUSLY            (I)  L' /         #GB
C    +       ' NEW NUMBER TO ASSIGN                   (I)  NNF(L)')     #GB
C1045 FORMAT(' --  L NNF(L) ?')                                         #GB
C2040 FORMAT(2I6,T61,'$ L NNF(L)')                                      #GB
C1050 FORMAT(' FIRST COMPONENT OF THE TRANSLATIION    (R)  X'/          #GB
C    +       ' SECOND COMPONENT                       (R)  Y'/          #GB
C    +       ' THIRD COMPONENT                        (R)  Z')          #GB
C1055 FORMAT(' --  X. Y. Z. ?')                                         #GB
C2050 FORMAT(3E15.7E2,T61,'$  X. Y. Z. ')                               #GB
C1060 FORMAT(' ROTATION ANGLE IN DEGREES              (R)  TETA '/      #GB
C    +       ' ABSCISSA OF THE CENTRE OF ROTATION     (R)  X'/          #GB
C    +       ' THE ORDINATE                           (R)  Y'/          #GB
C    +       ' ITS SIDE                               (R)  Z'/          #GB
C    +       ' X COMPONENT OF THE AXIS OF ROTATION    (R)  VX'/         #GB
C    +       ' Y COMPONENT                            (R)  VY'/         #GB
C    +       ' Z COMPONENT                            (R)  VZ')         #GB
C1065 FORMAT(' --  TETA. X. Y. Z. VX. VY. VZ. ?')                       #GB
C2060 FORMAT(3E15.7E2,T61,'$ AXIS OF ROTATION'/                         #GB
C    +       4E15.7E2,T61,'$ TETA. X. Y. Z. ')                          #GB
C1070 FORMAT(' COEFFICIENTS OF THE PLANE OF SYMMETRY ',                 #GB
C    +       'AX+BY+CZ+D=0  (3R) ')                                     #GB
C1075 FORMAT(' --  A. B. C. D. ?')                                      #GB
C2070 FORMAT(4E15.7E2,T61,'$ A. B. C. D.')                              #GB
C1080 FORMAT(' EXPANSION COEFFICIENT W.R.T. X         (R)  DILX'/       #GB
C    +       '                       W.R.T. Y         (R)  DILY'/       #GB
C    +       '                       W.R.T. Z         (R)  DILZ'/       #GB
C    +       ' ABSCISSA OF AN INVARIANT POINT         (R)  XINV'/       #GB
C    +       ' ITS ORDONATE                           (R)  YINV'/       #GB
C    +       ' ITS SIDE                               (R)  ZINV')       #GB
C1085 FORMAT(' --  DILX DILY DILY XINV YINV ZINV ?')                    #GB
C2080 FORMAT(E15.7E2,2X,E15.7E2,2X,E15.7E2,T61,'$  DILX DILY DILZ'/     #GB
C    +       E15.7E2,2X,E15.7E2,2X,E15.7E2,T61,'$  XINV YINV ZINV')     #GB
C1090 FORMAT(' LEVEL OF THE RESULTING MESH            (I)  NIVEA3'/     #GB
C    +       ' PRECISION OF GLUING TOGETHER           (R)  EPS'/        #GB
C    +       ' OPTION FOR GLUING THE BOUNDARIES       (I)  IOPT'/       #GB
C    +       '  **  0 : GLUING TOGETHER PURELY GEOMETRIC '/             #GB
C    +       '      1 : TAKE INTO ACCOUNT THE REFERENCE NUMBERS')       #GB
C1095 FORMAT(' --  NIVEA3 EPS IOPT ?')                                  #GB
C2090 FORMAT(4I6,E13.5E2,I6,T51,'$ IMP NIV1 NIV2 NIV3 EPS IOPT')        #GB
C
 1000 FORMAT(' PARAMETRE D'' IMPRESSION                (I)  IMPRE'/     #F
     +       ' NIVEAU DU MAILLAGE INITIAL             (I)  NIVEA1'/     #F
     +       ' NIVEAU DU MAILLAGE RESULTAT            (I)  NIVEA2')     #F
 1005 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?')                              #F
 1010 FORMAT(' PARAMETRE D'' IMPRESSION                (I)  IMPRE'/     #F
     +       ' NIVEAU DU MAILLAGE UN                  (I)  NIVEA1'/     #F
     +       ' NIVEAU DU MAILLAGE DEUX                (I)  NIVEA2')     #F
 2000 FORMAT(3I6,T61,'$ IMPRE NIVEA1 NIVEA2 ')                          #F
 1020 FORMAT(' NOMBRE DE NOUVEAUX NUMEROS DE REFERENCE      (I)  NBNNF '#F
     +/' NOMBRE DE NOUVEAUX NUMEROS DE SOUS-DOMAINES  (I)  NBNNSD')     #F
 1025 FORMAT(' --  NBNNF NBNNSD ?')                                     #F
 2020 FORMAT(2I6,T61,'$ NBNNF NBNNSD')                                  #F
 1030 FORMAT(' PAR SOUS-DOMAINE A MODIFIER : '/                         #F
     +       ' NUMERO DU SOUS-DOMAINE AVANT           (I)  L' /         #F
     +       ' NOUVEAU NUMERO A AFFECTER              (I)  NNDSD(L)')   #F
 1035 FORMAT(' --  L NNDSD(L) ?')                                       #F
 2030 FORMAT(2I6,T61,'$ L NNDSD(L)')                                    #F
 1040 FORMAT(' PAR REFERENCE A MODIFIER : '/                            #F
     +       ' NUMERO DE REFERENCE AVANT              (I)  L' /         #F
     +       ' NOUVEAU NUMERO A AFFECTER              (I)  NNF(L)')     #F
 1045 FORMAT(' --  L NNF(L) ?')                                         #F
 2040 FORMAT(2I6,T61,'$ L NNF(L)')                                      #F
 1050 FORMAT(' PREMIERE COMPOSANTE DE LA TRANSLATION  (R)  X'/          #F
     +       ' DEUXIEME COMPOSANTE                    (R)  Y'/          #F
     +       ' TROISIEME COMPOSANTE                   (R)  Z')          #F
 1055 FORMAT(' --  X. Y. Z. ?')                                         #F
 2050 FORMAT(3E15.7E2,T61,'$  X. Y. Z. ')                               #F
 1060 FORMAT(' ANGLE DE ROTATION EN DEGRES            (R)  TETA '/      #F
     +       ' ABSCISSE DU CENTRE DE ROTATION         (R)  X'/          #F
     +       ' SON ORDONNEE                           (R)  Y'/          #F
     +       ' SA COTE                                (R)  Z'/          #F
     +       ' COMPOSANTE EN X DE L''AXE DE ROTATION   (R)  VX'/        #F
     +       ' COMPOSANTE EN Y                        (R)  VY'/         #F
     +       ' COMPOSANTE EN Z                        (R)  VZ')         #F
 1065 FORMAT(' --  TETA. X. Y. Z. VX. VY. VZ. ?')                       #F
 2060 FORMAT(3E15.7E2,T61,'$ AXE DE ROTATION'/                          #F
     +       4E15.7E2,T61,'$ TETA. X. Y. Z. ')                          #F
 1070 FORMAT(' COEFFICIENTS DU PLAN DE SYMETRIE AX+BY+CZ+D=0  (3R) ')   #F
 1075 FORMAT(' --  A. B. C. D. ?')                                      #F
 2070 FORMAT(4E15.7E2,T61,'$ A. B. C. D.')                              #F
 1080 FORMAT(' COEFFICIENT DE DILATATION SELON X      (R)  DILX'/       #F
     +       '                           SELON Y      (R)  DILY'/       #F
     +       '                           SELON Z      (R)  DILZ'/       #F
     +       ' ABSCISSE D''UN POINT INVARIANT          (R)  XINV'/      #F
     +       ' SON ORDONNEE                           (R)  YINV'/       #F
     +       ' SA COTE                                (R)  ZINV')       #F
 1085 FORMAT(' --  DILX DILY DILY XINV YINV ZINV ?')                    #F
 2080 FORMAT(E15.7E2,2X,E15.7E2,2X,E15.7E2,T61,'$  DILX DILY DILZ'/     #F
     +       E15.7E2,2X,E15.7E2,2X,E15.7E2,T61,'$  XINV YINV ZINV')     #F
 1090 FORMAT(' NIVEAU DU MAILLAGE RESULTAT            (I)  NIVEA3'/     #F
     +       ' PRECISION DU RECOLLEMENT               (R)  EPS'/        #F
     +       ' OPTION POUR RECOLLER LES FRONTIERES    (I)  IOPT'/       #F
     +       '  **  0 : RECOLLEMENT PUREMENT GEOMETRIQUE '/             #F
     +       '      1 : ON TIENT COMPTE DES NUMEROS DE REFERENCE')      #F
 1095 FORMAT(' --  NIVEA3 EPS IOPT ?')                                  #F
 2090 FORMAT(4I6,E13.5E2,I6,T51,'$ IMP NIV1 NIV2 NIV3 EPS IOPT')        #F
C
      END
