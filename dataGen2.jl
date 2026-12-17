###########################################################################################################
#            Antitrust Model Main Code                                                                    #
#            July 2022                                                                                    #
#            John S. Schuler                                                                              #
#            Experiment Version                                                                           #
#                                                                                                         #
###########################################################################################################
using Distributed
using Combinatorics
@everywhere using CSV
@everywhere using DataFrames
using DataFramesMeta
@everywhere using Distributions
@everywhere using InteractiveUtils
@everywhere using Graphs 
@everywhere using Random
@everywhere using JLD2
@everywhere using Dates
include(joinpath(@__DIR__, "pathConfig.jl"))
include(joinpath(@__DIR__, "sweepRecovery.jl"))
include(joinpath(@__DIR__, "experimentConfig.jl"))
modelPaths=prepareModelPaths(resolveModelPaths())
experiment=experimentFromEnv()

# now Step 1: Generate the control structure

# 50 populations (seed1) x 5 reps (seed2) x 2 privacy levels = 500 runs per shard.
# Many populations with few reps each keeps runs close to independent if the
# population draw (agents and network) affects the outcome.
sweeps=50
reps=5

# Seeds are drawn without replacement from a wide range, so no two populations
# in a shard share a seed1 and no two runs share a seed2 (with 10000 values and
# replacement, 50 seed1 draws collide about 12% of the time).
seedRange=1:1_000_000_000
seed1Vec=sort(repeat(sample(seedRange,sweeps,replace=false),2*reps))
seed2Vec=rand(DiscreteUniform(1,10000),2*sweeps*reps)

# how many agents care a lot about privacy?
# higher value means fewer care 
#privacyValVec=sort(repeat(rand(Uniform(.1,.1),sweeps),reps))
privacyValVec=repeat([.5,1.0],sweeps*reps)
#privacyBeta=Beta.(1.0,privacyVal)
# how close does the offered search result have to be before the agent accepts it?
searchResolutionVec=repeat([.05,.05],sweeps*reps)
# we need a Poisson process for how many agents act exogenously 
#switchPctVec=sort(repeat(rand(Uniform(0.05,0.05),sweeps),reps))
switchPctVec=repeat([.05,.05],sweeps*reps)
#agtCntVec=sort(repeat(rand(DiscreteUniform(100,100),sweeps),reps))
agtCntVec=repeat([100,100],sweeps*reps)
#poissonDist=sort(repeat(Poisson.(switchPct.*agtCnt),reps))
# and a probability distribution for how much agents search 
# set the Graph structure
#pctConnectedVec=sort(repeat(rand(Uniform(),sweeps),reps))
pctConnectedVec=repeat([.2,.2],sweeps*reps)
expDegreeVec=floor.(Int64,pctConnectedVec.*agtCntVec)
#βVec=sort(repeat(rand(Uniform(),sweeps),reps))
βVec=repeat([.5,.5],sweeps*reps)
# Finally, we need a Poisson parameter to how much agents search
#searchQtyVec=sort(repeat(rand(Uniform(100,100),sweeps),reps))
searchQtyVec=repeat([100,100],sweeps*reps)
modRunVec=repeat([500,500],sweeps*reps)

currTime=now()

ctrlFrame=DataFrame()
ctrlFrame[!,"dateTime"]=repeat([currTime],2*sweeps*reps)
ctrlFrame[!,"seed1"]=seed1Vec
ctrlFrame[!,"seed2"]=seed2Vec
ctrlFrame[!,"key"]=string.(repeat([currTime],2*sweeps*reps)).*"-".*string.(seed1Vec) .*"-".*string.(seed2Vec).*"-"
ctrlFrame[!,"privacyVal"]=privacyValVec
ctrlFrame[!,"searchResolution"]=searchResolutionVec
ctrlFrame[!,"switchPct"]=switchPctVec
ctrlFrame[!,"agtCnt"]=agtCntVec
ctrlFrame[!,"pctConnected"]=pctConnectedVec
#println("Debug")
#println(size(ctrlFrame))
#println(length(expDegreeVec))
ctrlFrame[!,"expDegree"]=expDegreeVec
ctrlFrame[!,"β"]=βVec
ctrlFrame[!,"searchQty"]=searchQtyVec
ctrlFrame[!,"modRun"]=modRunVec
ctrlFrame[!,"order"].=0
ctrlFrame[!,"initialized"]=repeat([false],size(ctrlFrame)[1])
# now, pick the single intervention scenario this container runs
# (ANTITRUST_EXPERIMENT: "baseline", "vpn", "deletion", or "sharing")
# -10 for a tick means that event never happens

ticks=experimentTicks(experiment)
tickFrame=DataFrame(duckTick=[ticks.duckTick], vpnTick=[ticks.vpnTick],
                     deletionTick=[ticks.deletionTick], sharingTick=[ticks.sharingTick])

ctrlFrame=crossjoin(ctrlFrame,tickFrame)
ctrlFrame.seed2=sample(seedRange,size(ctrlFrame)[1],replace=false)
ctrlFrame.key=ctrlFrame.key.*string.(1:size(ctrlFrame)[1])
ctrlFrame[!,"initialized"]=repeat([false],size(ctrlFrame)[1])

ctrlFrame[!, "complete"] = falses(size(ctrlFrame, 1))
println(ctrlFrame)
CSV.write(modelDataFile("ctrl"), ctrlFrame,header = true,append=true)
# now save it as JLD2
saveSweepControl(ctrlFrame, modelPaths.controlFile)
