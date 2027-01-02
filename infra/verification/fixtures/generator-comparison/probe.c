/* The target compiler measures storage independently of the host ABI.
 * None of these symbols is linked into the step ELF. */
#include "GeneratorComparison_DiscreteProcessCovariance.h"

#ifdef REFERENCE
char io_bytes[sizeof a + sizeof g + sizeof q + sizeof(float) + sizeof p];
#else
extern DiscreteProcessCovarianceState instance;
char io_bytes[sizeof instance.A + sizeof instance.G + sizeof instance.Q +
              sizeof instance.dt + sizeof instance.P];
char state_bytes[sizeof instance];
char scratch_bytes[RUMOCA_DISCRETEPROCESSCOVARIANCE_SCRATCH_BYTES];
#endif

#if defined(LOOP)
char scratch_bytes[sizeof work];
#elif defined(CASADI)
char pointer_table_bytes[sizeof arguments + sizeof results];
#if WORK_COUNT > 0
char scratch_bytes[sizeof work];
#endif
#endif
