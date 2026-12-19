! File VersionID:
!   $Id: WetSpa_variables.f90 v2 2018-06-28 Ali_SAFARI $
! ----------------------------------------------------------------------
! File Name:    variables.for
! Content:      common variables of modular SWAP code
! Sections:     time & control, meteo, irrigation, crop, soilwater, macropore, surfacewater, heat, snow, solute
      module  WetSpa_variables
      implicit none
      save
      include 'WetSpa_arrays.fi'


! --- time & control variables
REAL 			:: start		! time from start of simulation
REAL 			:: finish		! end time of simulation
REAL 			:: RunTime		! runtime of simulation

INTEGER			:: ncols		! 
INTEGER			:: nrows		! 
INTEGER			:: Len_CWD		! character length of full path to the project working directory
INTEGER			:: Len_WetSpa		! character length of full path to the WetSpa directory
INTEGER,dimension(8) 	:: values		! all time components from date to time

CHARACTER(5)  		:: zone			! time zone
CHARACTER(8)  		:: date			! Current date
CHARACTER(10) 		:: time			! Current time
CHARACTER (LEN=13) 	:: help			! skipping text
CHARACTER(len=512) 	:: CWD
CHARACTER(len=512) 	:: WetSpa_WrkDir	! Path to work directory
CHARACTER (len=512)	:: WatershedName	! Name of project
CHARACTER(len=512) 	:: Mean_SP_filename	!filename of Mean_Spatial_Parameters
CHARACTER(len=101) 	:: help1,help2
CHARACTER(len=512) 	:: Model_Execuables
CHARACTER(len=512) 	:: WetSpa_Execuables

! --- variables of Mean Spatial Parameters
INTEGER,allocatable 	:: Watershed1D (:) 	!ID number of subbasins
INTEGER,allocatable 	:: Thiessen_p1D(:) 	!ID number of Thissen polygons
INTEGER,allocatable 	:: Thiessen_e1D(:) 	!ID number of Thissen polygons for mean aerial potential evapotranspiration(PET)
INTEGER,allocatable 	:: Thiessen_t1D(:) 	!ID number of Thissen polygons for mean aerial temperature
INTEGER,allocatable 	:: Watershed2D (:,:) 	!ID number of subbasins
INTEGER,allocatable 	:: Thiessen_p2D(:,:) 	!ID number of Thissen polygons for mean aerial precipitation
INTEGER,allocatable 	:: Thiessen_e2D(:,:) 	!ID number of Thissen polygons for mean aerial potential evapotranspiration(PET)
INTEGER,allocatable 	:: Thiessen_t2D(:,:) 	!ID number of Thissen polygons for mean aerial temperature
INTEGER		 	:: NSUBS		!number of subbasins
INTEGER,allocatable 	:: Cell(:)		!cell numbers within the subbasins
INTEGER,allocatable 	:: Station_P(:)		! number of precipitation stations within each subbasin --->NSUBS
INTEGER,allocatable 	:: Station_E(:)		! number of PET stations within each subbasin
INTEGER,allocatable 	:: Station_T(:)		! number of temperature stations within each subbasin 

REAL,allocatable	:: Elevation2D(:,:)	! cell elevation in meter
REAL,allocatable	:: Runoff_Co2D(:,:)
REAL,allocatable	:: Slope2D(:,:)
REAL,allocatable	:: Rootdepth2D(:,:)
REAL,allocatable	:: Conductivity2D(:,:)
REAL,allocatable	:: Porosity2D(:,:)
REAL,allocatable	:: Fieldcap2D(:,:)
REAL,allocatable	:: Poreindex2D(:,:)
REAL,allocatable	:: Wiltingpoint2D(:,:)
REAL,allocatable	:: Residual2D(:,:)
REAL,allocatable	:: Interc_Max2D(:,:)
REAL,allocatable	:: Interc_Min2D(:,:)
REAL,allocatable	:: Depression2D(:,:)
REAL,allocatable	:: Mean2D(:,:)	! mean Spatial Parameter values (:,15)
REAL,allocatable	:: Elevation1D(:,:)	! cell elevation in meter
REAL,allocatable	:: Runoff_Co1D(:,:)
REAL,allocatable	:: Slope1D(:,:)
REAL,allocatable	:: Rootdepth1D(:,:)
REAL,allocatable	:: Conductivity1D(:,:)
REAL,allocatable	:: Porosity1D(:,:)
REAL,allocatable	:: Fieldcap1D(:,:)
REAL,allocatable	:: Poreindex1D(:,:)
REAL,allocatable	:: Wiltingpoint1D(:,:)
REAL,allocatable	:: Residual1D(:,:)
REAL,allocatable	:: Interc_Max1D(:,:)
REAL,allocatable	:: Interc_Min1D(:,:)
REAL,allocatable	:: Depression1D(:,:)
REAL			:: Mean1D(15)	! mean Spatial Parameter values
REAL,allocatable	:: SUBAREA(:)	! area of each Subwatershed 
REAL,allocatable	:: IMP(:)
REAL 			:: k_IMP		! percentage of IMPervious area
REAL 			:: kc										


! --- Auxilary variable
INTEGER 		:: i,j,k,m,n,ii,jj,mmm									
      end module WetSpa_variables
