         SUBROUTINE EDACQF(M)
C ********************************************************
C BUT: DESCRIPTION DES CARACTERISTIQUES DE  L'ELEMENT
C ---  DE COQUE DE REVOLUTION SEGM ACQF AVEC CHARGEMENT
C      SANS SYMETRIE.
C
C INITIALISATION DES TABLEAUX MD ET XDP : CF BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR F.TOUZE LAL AVRIL 1989
C ********************************************************
        INTEGER M(*),MD(48),LD,ICHAR4
        REAL XD(9),XDP(8)
        EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
C
        DATA MD/47,0,0,0,200067,2,2,2,0,2,4,1,1,0,1,16*0,
     *          4,1,1,2,1,3,1,4,1,1,1,1,1,1,1,1,1/
        DATA LD,XDP/8,0.,0.,1.,0.,0.,0.,1.,0./
C
        MD(2) = ICHAR4('ELAS')
        MD(3) = ICHAR4('SEGM')
        MD(4) = ICHAR4('ACQF')
        CALL TRCHTA('DEPLAC. RADIAL     ',MD(16),4)
        CALL TRCHTA('DEPLAC. TANGENT    ',MD(20),4)
        CALL TRCHTA('DEPLAC. AXIAL      ',MD(24),4)
        CALL TRCHTA('ROTATION           ',MD(28),4)
        CALL DOMAIL(M,M,MD,XD)
        RETURN
        END
