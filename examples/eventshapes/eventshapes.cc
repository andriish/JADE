// eventshapes: reads a BOS file written by superv, calculates event shape variables of every event as jtjob does and
// writes them to a ROOT ntuple.
//
//   eventshapes <input BOS file> <output ROOT file> [maximum number of events]
//
// The BOS file is read with the BOS library of the JADE software (Fortran: BINT, BREAD, BDLG, the memory of the banks in
// the common block /BCS/), the particles of an event are made as in jtuple/src/jtevnt.F:
//   - the tracks of the bank PATR: the momentum at the point of the closest approach to the event vertex from CRDOCA
//     (ZE4VVX for the vertex), the pion mass, and the cuts of jtjob on the numbers of hits, z of the track, the distance
//     to the beam and the momentum;
//   - the clusters of the lead glass of the bank LGCL above the energy cut: massless particles with the direction of
//     the cluster;
// and the event shapes of the list of tracks and clusters ("TDTC", "CPDTC" of the ntuple of jtjob) come from the routine
// QQEVSH of jtuple (the library ntuple): T = 1 - thrust, and the C parameter. The matching of the clusters to the tracks
// (the jtjob variables "after JADE matching") and the options ZE4VMODE and PEDRO are not made.
//
// The input file is read from the Fortran unit 2. A Fortran runtime opens an unconnected unit as the file fort.2 of
// the working directory: the program makes this file as a symbolic link to the input file and removes it at the end.
// The byte order of the input file is that of the Fortran runtime for the unit 2 (the files of superv are big-endian:
// GFORTRAN_CONVERT_UNIT="native;big_endian:2").
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <iostream>
#include <string>
#include <system_error>

#include "TFile.h"
#include "TNtuple.h"

// ---- the Fortran routines and the common block of the JADE software (gfortran naming: lower case, one underscore)
constexpr int MBOS = 80000;  // the size of the memory of the BOS banks, in words
extern "C" {
int bcs_[MBOS];  // COMMON /BCS/, the memory of the banks (words of 4 bytes)
void bint_(const int* nw, const int* nsplit, const int* nlink, const int* nsave);  // initialisation of BOS
void bdlg_();                                                                     // drop the banks of the event
int bread_(const int* unit);  // BREAD(unit,*,*): 0 an event was read, 1 read error, 2 end of file
int ibln_(const int* name);   // the index of the pointer to the bank (the name: 4 characters in a word)
void headfx_();               // the half-words of the bank HEAD of real data in the order of this machine
void ze4vvx_(float* vertex, int* ntrz);  // the event vertex
void prtoci_(const int* ip, float* cap, float* rmin, float* phim, float* sig);  // the circle of a track
void crdoca_(const int* ip, const float* vertex, float* p, float* rdoca, float* charge);  // the momentum
// the event shapes from the 4-momenta (ptrak(idim,n)): T=1-thrust, the two other thrust values, the masses and
// broadenings, the C and D parameter, the sphericity, the aplanarity, ...
void qqevsh_(const int* idim, const int* ntrak, const float* ptrak, float* t, float* tma, float* tmi, float* mh,
             float* ml, float* bt, float* bw, float* cp, float* dp, float* s, float* a, float* akp);
}

// the memory of the banks as in Fortran: the index starts at 1; the words, the reals and the half-words of the words
static int IW(int i) { return bcs_[i - 1]; }
static float RW(int i) {
  float f;
  std::memcpy(&f, &bcs_[i - 1], sizeof f);
  return f;
}
static int HW(int i) {
  std::int16_t h;
  std::memcpy(&h, reinterpret_cast<const char*>(bcs_) + 2 * (i - 1), sizeof h);
  return h;
}
static int bank(const char* name) {  // pointer to the bank with the 4 characters name, 0 if there is no such bank
  int word;
  std::memcpy(&word, name, sizeof word);
  return IW(ibln_(&word));  // IBLN gives the index of the pointer in /BCS/, as IW(IBLN('HEAD')) in Fortran
}

int main(int argc, char** argv) {
  if (argc < 3) {
    std::cerr << "usage: eventshapes <input BOS file> <output ROOT file> [maximum number of events]\n";
    return 2;
  }
  const std::string input = argv[1], output = argv[2];
  const long maxevents = argc > 3 ? std::atol(argv[3]) : 0;  // 0: all

  // the cuts of jtjob (jtuple/src/jtsetr.F, the defaults)
  const int nhrpct = 20, nhrzct = 12;  // numbers of hits of a track in (r,phi) and in z
  const float zvct = 350.f, rminct = 50.f, pcut = 0.1f;  // |z| of the track, distance to the beam (mm), p (GeV)
  const float elgct = 0.150f;                           // energy of a cluster (GeV)
  const float mpi = 0.140f;                             // the pion mass (jtevnt.F)
  const int itkdm = 5, maxtrk = 501;                    // the dimensions of the arrays of jtevnt.F

  // the input file: the Fortran unit 2 is the file fort.2
  const int unit = 2;
  namespace fs = std::filesystem;
  const fs::path link = "fort.2";
  std::error_code ec;
  if (fs::exists(fs::symlink_status(link, ec))) {
    std::cerr << "eventshapes: the file " << link << " exists in the working directory, remove it\n";
    return 2;
  }
  if (!fs::exists(input)) {
    std::cerr << "eventshapes: cannot find " << input << "\n";
    return 2;
  }
  fs::create_symlink(fs::absolute(input), link, ec);
  if (ec) {
    std::cerr << "eventshapes: cannot make the link " << link << ": " << ec.message() << "\n";
    return 2;
  }

  TFile file(output.c_str(), "RECREATE");
  if (file.IsZombie()) {
    std::cerr << "eventshapes: cannot write " << output << "\n";
    fs::remove(link, ec);
    return 2;
  }
  // the ntuple: the event, the numbers of tracks and clusters, the visible energy and the two event shapes
  TNtuple ntuple("eventshapes", "event shapes of the JADE events",
                 "run:event:ebeam:ntrk:ncls:evis:thrust:cpar");

  const int nw = MBOS, nsplit = MBOS / 2, nlink = MBOS / 8, nsave = 0;
  bint_(&nw, &nsplit, &nlink, &nsave);

  static float ptrak[501][5];  // the 4-momenta of the tracks and of the clusters: (px, py, pz, E)
  long nevents = 0, nshape = 0;
  while (true) {
    bdlg_();  // drop the banks of the previous event, else the memory fills up
    const int status = bread_(&unit);
    if (status != 0) {
      if (status == 1) std::cerr << "eventshapes: error reading the BOS file\n";
      break;
    }
    headfx_();  // the half-words of the bank HEAD in the order of this machine
    const int nphead = bank("HEAD");
    if (nphead <= 0) continue;
    ++nevents;
    const int run = HW(2 * nphead + 10), event = HW(2 * nphead + 11);
    const float ebeam = HW(2 * nphead + 29) / 1000.f;  // the beam energy in GeV

    // the tracks of the bank PATR
    int ntrak = 0, ntrk = 0;
    const int nppatr = bank("PATR");
    if (nppatr > 0 && IW(nppatr + 2) > 0) {
      float vertex[3] = {0.f, 0.f, 0.f};
      int ntrvx = 0;
      ze4vvx_(vertex, &ntrvx);
      const int ntr = IW(nppatr + 2), nword = IW(nppatr + 3), ipstrt = IW(nppatr + 1) + nppatr;
      for (int k = 0; k < ntr; ++k) {
        const int ip = ipstrt + k * nword;
        const int nhitrp = IW(ip + 24), nhitrz = IW(ip + 33);
        const float zvtrk = RW(ip + 31);
        float cap, rmin, phim, sig, p[3], rdoca[3], charge;
        prtoci_(&ip, &cap, &rmin, &phim, &sig);
        crdoca_(&ip, vertex, p, rdoca, &charge);
        float ptot = std::sqrt(p[0] * p[0] + p[1] * p[1] + p[2] * p[2]);
        // the selection of jtevnt.F (without ZE4VMODE and PEDRO)
        if (nhitrp < nhrpct || nhitrz < nhrzct || std::fabs(zvtrk) > zvct || std::fabs(rmin) > rminct ||
            ptot < pcut || ptot > 4.f / 3.f * ebeam || !std::isfinite(ptot))
          continue;
        if (ntrak >= maxtrk) break;
        for (int j = 0; j < 3; ++j) ptrak[ntrak][j] = p[j];
        ptrak[ntrak][3] = std::sqrt(ptot * ptot + mpi * mpi);
        ptrak[ntrak][4] = 0.f;
        ++ntrak;
      }
    }
    ntrk = ntrak;

    // the clusters of the lead glass of the bank LGCL: massless particles in the direction of the cluster
    int ncls = 0;
    const int nplgcl = bank("LGCL");
    if (nplgcl > 0) {
      const int ip1 = IW(nplgcl + 1), ip3 = IW(nplgcl + 3);
      const int nclst = IW(nplgcl + ip1 + 2), nword = IW(nplgcl + ip1 + 20);
      if (nclst > 0 && nclst < 500 && nword >= 8 && nword < 100) {  // a bank that makes sense
        const int ipstrt = nplgcl + ip3 - 1;
        for (int k = 0; k < nclst; ++k) {
          const int ip = ipstrt + k * nword;
          const float eclus = RW(ip + 2);  // the energy of the cluster (NaN for a cluster without energy)
          if (!std::isfinite(eclus) || eclus <= elgct) continue;
          if (ntrak >= maxtrk) break;
          for (int j = 1; j <= 3; ++j) ptrak[ntrak][j - 1] = RW(ip + 8 + j) * eclus;
          ptrak[ntrak][3] = eclus;
          ptrak[ntrak][4] = 0.f;
          ++ntrak;
          ++ncls;
        }
      }
    }

    // the visible energy and the event shapes of the tracks and the clusters together
    float evis = 0.f;
    for (int i = 0; i < ntrak; ++i) evis += ptrak[i][3];
    float thrust = -1.f, cpar = -1.f;
    if (ntrak > 2) {
      float t, tma, tmi, mh, ml, bt, bw, cp, dp, s, a, akp;
      qqevsh_(&itkdm, &ntrak, &ptrak[0][0], &t, &tma, &tmi, &mh, &ml, &bt, &bw, &cp, &dp, &s, &a, &akp);
      thrust = t;  // 1 - thrust
      cpar = cp;
      if (t >= 0.f) ++nshape;
    }
    ntuple.Fill(run, event, ebeam, ntrk, ncls, evis, thrust, cpar);
    if (nevents % 50 == 0) std::cout << "eventshapes: " << nevents << " events\n";
    if (maxevents > 0 && nevents >= maxevents) break;
  }

  file.Write();
  file.Close();
  fs::remove(link, ec);
  std::cout << "eventshapes: " << nevents << " events read, " << nshape << " with event shapes (at least 3 particles), "
            << "ntuple 'eventshapes' in " << output << "\n";
  return nevents > 0 ? 0 : 1;
}
