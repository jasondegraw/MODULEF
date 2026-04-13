      subroutine quid(p0,ptf)
c     Renvoie des renseignements sur l'element designe par p0
      integer ptf
      real p0(3)
      include 'td2d.ins'
      include 'bds.ins'
      external inelm,longg
      logical  inelm
      integer longg
c ======================================================================
      integer i,nue,nuf,nbso,ptoc1,ptoc,ptso,pto,pto1,dim,lbuf
      integer typag(3),solut(3),nbcsol(3),nbsol(3)
      character*256 buf
      
      if(ptf.le.0)then
        call instxt(outfil,'QUID: PAS DE FENETRE DE DEFINIE')           #FR
c       call instxt(outfil,'QUID: NO MARKED WINDOW')                    #GB
        call afftxt(outfil)
        return
      endif   
      dim=dimfen(ptf)
      write(buf,'(a,3g16.7)')
     +      'QUID  element clique en '                                  #FR
c    +      'QUID  element click at '                                   #GB
     +     ,(p0(i),i=1,dim)
      call instxt(outfil,buf)
      call afftxt(outfil)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

c     recherche triangle de depart
      nue=0
c     recherche de l'element dans lequel se trouve le point p0  
      ptoc1=ptocc(ptf)      ! pointeur sur occurence 
1     continue              ! pour tous les objets de la fenetre 
      if(ptoc1.gt.0)then
        pto1=ptobj(ptoc1)
c       y a t'il un triangle contenant le point de depart p0
        if(inelm(p0,nue,nuf,dim,xm(adcoor(pto1))
     +    ,m(adsom(pto1)),m(advoi(pto1)),m(adtyp(pto1))
     +    ,nbsobj(pto1),nbeobj(pto1) ) )
     +  then
          pto=pto1
          ptoc=ptoc1
          goto  100
        endif
        ptoc1=nxtocc(ptoc1)
        goto 1
      endif
      call instxt(outfil,'QUID: ON N''A PAS TROUVE L''ELEMENT')         #FR
c     call instxt(outfil,'QUID: WE CA NOT FIND THE ELEMENT')            #GB
      call afftxt(outfil)
      print*,'QUID: PAS TROUVE L''ELEMENT'
      return   ! on n'a rien trouve

100   continue
      if(tracet.ne.0)then
cx        write(tracet,*)' quid'
      endif
      write(buf,'(a,a,a)')
     +                    'Dans l''objet "'                             #FR
c    +                    'In the object "'                             #GB
     +                    ,namobj(pto)(1:lnamobj(pto)),'"'
      call instxt(outfil,buf)
      call afftxt(outfil)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      write(buf,'(a,a)')'De type:  ',typobj(pto)                        #FR
c     write(buf,'(a,a)')'Of type:  ',typobj(pto)                        #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      write(buf,'(a,i9,a,i4)')
     +       'L''element est le',nue,' clique sur sa face',nuf          #FR
c    +       'The element is the',nue,' click on its face',nuf          #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      lbuf=longg(buf)
      print*,buf(1:lbuf)
        do nbso=1,3
          ptso=ptsolu(nbso,ptoc1)
          if(ptso.gt.0)then  ! topologie + solution 
            typag(nbso)=typage(ptso)
            if(typage(ptso).eq.solu_som)then    ! solution aux sommets
              nbcsol(nbso)=nbcobj(ptso)      !nombre de champs de la solution
              nbsol(nbso)=nbsobj(ptso)       ! nombre d'elements de la solution
              solut(nbso)=adsol(ptso)        ! adresse de la solution 
            else     ! solution aux elements 
              nbcsol(nbso)=nbcobj(ptso)     !nombre de champs de la solution
              nbsol(nbso)=nbeobj(ptso)      ! nombre d'elements de la solution
              solut(nbso)=adsol(ptso)       ! adresse de la solution 
            endif
          else     ! topologie  seule
            typag(nbso)=topologie
            nbsol(nbso)=1    ! nombre d'elements de la solution
            solut(nbso)=1    ! adresse de la solution 
            nbcsol(nbso)=1   ! nombre de champs de la solution
          endif
        enddo
      call quidelm(p0,nue,nuf,dim,xm(adcoor(pto1))
     +    ,m(adsom(pto1)),m(advoi(pto1)),m(adtyp(pto1))
     +    ,m(adrefs(pto1)),m(adrefe(pto1)),m(adreff(pto1))
     +    ,nbsobj(pto1),nbeobj(pto1)
     +    ,xm(solut(1)),xm(solut(2)),xm(solut(3))
     +    ,typag,nbcsol,nbsol)
      call afftxt(outfil)
      end

