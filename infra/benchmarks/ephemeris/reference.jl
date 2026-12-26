using Ephemerides

const QUERY_COUNT = 20000
const KERNEL = only(ARGS)

function state_checksum(provider)
    checksum = 0.0
    for i in 1:QUERY_COUNT
        epoch = 600.0 * (i - 1) - 1000000.0
        state = ephem_vector6(provider, 3, 301, epoch)
        checksum += sum(1000 .* state)
    end
    return checksum
end

@assert pkgversion(Ephemerides) == v"1.2.1"
provider = EphemerisProvider([KERNEL])
for i in 1:33
    epoch = (i - 17) * 62500000.0
    println("sample ", epoch, " ", join(1000 .* ephem_vector6(provider, 3, 301, epoch), " "))
end
function index_time()
    elapsed = @elapsed for _ in 1:256
        EphemerisProvider([KERNEL])
    end
    return elapsed / 256
end
index_time()
state_checksum(provider)
println("index ", index_time())
for _ in 1:5
    elapsed = @elapsed checksum = state_checksum(provider)
    println("cached ", elapsed / QUERY_COUNT, " ", checksum)
end
