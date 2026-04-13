      subroutine creer_occ(pto,ptoc)
      integer pto,ptoc
c     cree une occurence de l'objet pointe par pto 
c     si ptoc =0 , on cree une occurence
c          sinon  on prend l'occurence pointee
c     in: pto,ptoc
c    out: ptoc
      include 'td2d.ins'
c ======================================================================
      integer pt

c      print*,'CREER_OCC: Pt0=',pto,' ptoc=',ptoc
      if(pto.le.0)return
      if(ptocc(fmark).le.0)then
        dimfen(fmark)=dimobj(pto)
      endif
      if(ptoc.le.0)then ! on insert a la fin 
        ptoc=freocc
        freocc=nxtocc(freocc)
        nxtocc(ptoc)=0
        pt=ptocc(fmark)
1       continue
        if(pt.gt.0)then
          if(nxtocc(pt).le.0)then
            nxtocc(pt)=ptoc
          else
            pt=nxtocc(pt)
            goto 1
          endif
        else
          ptocc(fmark)=ptoc
        endif
      endif
c     chaine l'occurence sur la fenetre
      if(typage(pto).eq.topologie)then
        ptobj(ptoc)=pto       ! TOPO 
        ptsolu(1,ptoc)=0      ! SOLUT  scalaire
        ptsolu(2,ptoc)=0      ! SOLUT  vectorielle
        ptsolu(3,ptoc)=0      ! SOLUT  tensorielle
        itrsdb(1,fmark)=no_interprete
        itrsdb(2,fmark)=no_interprete
        itrsdb(3,fmark)=no_interprete
      else
        if(nbcobj(pto).eq.1)then
          ptsolu(1,ptoc)=pto     ! SOLUT  scalaire
        elseif(nbcobj(pto).eq.dimobj(pto))then
          ptsolu(2,ptoc)=pto     ! SOLUT  vectorielle
        else
          ptsolu(3,ptoc)=pto     ! SOLUT  tensorielle
        endif
        call xtriso    ! calcul vmiso et vmaso et appel initbas(fmark)
      endif
      ptlcur(ptoc)=0      ! pointeur sur tableau des lignes de courants
      end
