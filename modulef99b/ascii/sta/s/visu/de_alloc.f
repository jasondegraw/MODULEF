      subroutine de_alloc(pto)
      integer pto
c     desalocation de pto
       include 'td2d.ins'
       include 'bds.ins'
c ======================================================================
      if(adtyp(pto).gt.0)call aldydl(m,adtyp(pto))  ! types des elements (triangles)
      if(adsom(pto).gt.0)call aldydl(m,adsom(pto))  ! sommets des elements 
      if(advoi(pto).gt.0)call aldydl(m,advoi(pto))  ! voisins 
      if(adflg(pto).gt.0)call aldydl(m,adflg(pto))  ! flag de visibilite des aretes et faces
      if(adorig(pto).gt.0)call aldydl(m,adorig(pto)) ! elements originaux
      if(adnume(pto).gt.0)call aldydl(m,adnume(pto)) ! numeros original des elements
      if(adrefe(pto).gt.0)call aldydl(m,adrefe(pto)) ! ref des elements ( numero de sous dom) 
      if(adreff(pto).gt.0)call aldydl(m,adreff(pto)) ! ref aretes et faces 
      if(adcoor(pto).gt.0)call aldydl(m,adcoor(pto)) ! coor des points 
      if(adrefs(pto).gt.0)call aldydl(m,adrefs(pto)) ! refs points 
      if(adnum(pto).gt.0)call aldydl(m,adnum(pto))  ! numeros originaux points
      if(adsol(pto).gt.0)call aldydl(m,adsol(pto))  ! solution
      adtyp(pto)=0
      adsom(pto)=0
      advoi(pto)=0
      adflg(pto)=0
      adorig(pto)=0
      adnume(pto)=0
      adrefe(pto)=0
      adreff(pto)=0
      adcoor(pto)=0
      adrefs(pto)=0
      adnum(pto)=0
      adsol(pto)=0
      end
