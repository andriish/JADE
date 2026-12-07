# The JADE software, the macOS counterpart of the RPM JADE.spec of HEPrpms (branch JADE,
# JADE/2026.11.0/JADE.spec): a snapshot of the master branch, built with the top-level CMake
# project (jadesoft, convert, jtuple, fptobos, h2root, datacatalog) and installed into the prefix.
# Homebrew has no -devel split: the static libraries and the CMake configuration
# (share/JADE/cmake/JADEConfig.cmake) are part of the same keg.
# No bottle block (bottles are built by .github/workflows/homebrew-bottles.yml and the block is
# added by .github/homebrew/install.sh). To update: change the commit, the date in the version
# and the sha256 of the archive.
class Jade < Formula
  include Language::Python::Shebang

  desc "Software of the JADE experiment at PETRA (DESY)"
  homepage "https://github.com/andriish/JADE"
  url "https://github.com/andriish/JADE/archive/87d2752eb90421ea9a9f2aebb35671c7086bbb0d.tar.gz"
  version "2026.11.0.20261207"
  sha256 "570565d1b468b5e9ab80d8bbb0012bfb0a3fccb55e8d626a855eea4c2324ca91"
  # no licence file upstream; individual files keep the licence notices they came with
  license :cannot_represent
  head "https://github.com/andriish/JADE.git", branch: "master"

  depends_on "cmake" => :build
  depends_on "gcc"
  depends_on "jade/hep/cernlib"
  depends_on "jade/hep/hepmc3"
  depends_on "libx11"
  depends_on "libxt"
  depends_on "openmotif"
  depends_on "python@3.14" # manage_jade_data (module sqlite3)
  depends_on "root"

  # LAPACK/BLAS come from Accelerate

  def install
    gcc_major_ver = Formula["gcc"].any_installed_version.major
    # On macOS only the versioned GNU-NN toolchains set the compilers (gcc-NN, gfortran-NN).
    # No CMAKE_BUILD_TYPE: the compiler flags of the old code are set by the project, as for the RPM.
    args = std_cmake_args + %W[
      -DCMAKE_BUILD_TYPE=
      -DJADE_TOOLCHAIN=GNU-#{gcc_major_ver}
      -DJADE_BITS=64
      -DCMAKE_INSTALL_LIBDIR=lib
      -DPython3_EXECUTABLE=#{Formula["python@3.14"].opt_bin}/python3.14
    ]
    system "cmake", "-S", ".", "-B", "build", *args
    system "cmake", "--build", "build"
    system "cmake", "--install", "build"
    rewrite_shebang detected_python_shebang, bin/"manage_jade_data"
  end

  test do
    # the luminosity of all runs, as the test TAKLUMI_LUMITABLE_1 of the test suite
    cp share/"JADESOFT/lumi.dat", testpath
    output = pipe_output(bin/"taklumi", "1 30397\n", 0)
    assert_match "INITIALIZATION FINISHED", output
    refute_match "Fortran runtime error", output
    assert_path_exists share/"JADE/cmake/JADEConfig.cmake"
    assert_path_exists bin/"jadez"
    assert_path_exists bin/"convert_hepmc_to_jade"
    assert_match "usage", shell_output("#{bin}/manage_jade_data --help")
  end
end
