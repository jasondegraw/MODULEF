      subroutine emshr1 (iop,jsom,jtri)
c     si bgptf = .true. => ou peut bouger les points frontieres
      include 'emc2_commons.ins'
      integer iop,jsom,jtri
      integer mxltr,ntri,i,j,k,s4(4),ra4(4),nse,opos4(1:4)
      parameter (mxltr= 100)
      integer mshele,lsttri(mxltr),lstvoi(mxltr),nbvois
      external emshge,mshele,acurxy
      real acurxy
      logical  emshge
      real xxx,yyy,xx1,yy1,aa1
      data opos4 /3,4,1,2/

      if( (.not.bgptf) .and. refs(jsom).ne.0) return
c     ++++++++++++++++++++++++++++++++++++++++++++++
      call lstrgl (lsttri,mxltr,ntri,jsom,jtri)
      if(ntri.eq.0) return
      xx1 = cr(1,jsom)
      yy1 = cr(2,jsom)
      aa1 = abcurv(jsom)
      xxx = 0
      yyy = 0
      nbvois = 0
      do 30 i=1,ntri
       nse =  mshele (-lsttri(i),s4,ra4)
       if(nse.ne.3.and.nse.ne.4) print *,'emshr1: nse,s4=',nse,s4
       do 20 j=1,nse
        if(s4(j).ne.jsom) then
          do 10 k=1,nbvois
           if(lstvoi(k).eq.s4(j)) goto 20
10         continue
          if(nbvois.ge.mxltr) goto 1000
          nbvois = nbvois +1
          lstvoi(nbvois) = s4(j)
          xxx = xxx + cr(1,s4(j))
          yyy = yyy + cr(2,s4(j))
        endif
20     continue
30    continue
      xxx = xxx/nbvois
      yyy = yyy/nbvois
      if(nbvois.le.0.) then
        print *,'emshr1: ERREUR nbvois = 0'
      else
        if(refs(jsom).eq.0) then
          cr(1,jsom) = xxx
          cr(2,jsom) = yyy
        else
          abcurv(jsom)=acurxy(refs(jsom),xxx,yyy,cr(1,jsom),cr(2,jsom))
          if(abcurv(jsom).le.0.or.abcurv(jsom).ge.1.) then
            cr(1,jsom) = xx1
            cr(2,jsom) = yy1
            abcurv(jsom) = aa1
            return
          endif
        endif
        do 40 i=1,ntri
          if(.not.emshge(lsttri(i))) then
c            print *,' on ne regularise pas car on genere '
c     +             ,' des elements mauvais nbvois =',nbvois
            cr(1,jsom) = xx1
            cr(2,jsom) = yy1
            abcurv(jsom) = aa1
            call drw3tx (.1,0.,0)
            call txt2d ('0',1,xx1,yy1)
            call txt2d ('O',1,xxx/nbvois,yyy/nbvois)
            return
          endif
40      continue
        if(iop.ne.0) then
          do 50 i=1,ntri
           call mshdwe (lsttri(i))
50        continue
        endif
      endif
      return
1000  continue
      call scrtch('ERREUR emshr1:trops de sommets voisin'//
     +            ' d''un autre sommet')
      call txt2d ('0',1,xx1,yy1)
      end
