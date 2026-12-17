using Test
using Distributions
using DataFrames
using CSV
using Graphs

include(joinpath(@__DIR__, "..", "pathConfig.jl"))
include(joinpath(@__DIR__, "..", "objects2.jl"))
include(joinpath(@__DIR__, "..", "initFunctions.jl"))
include(joinpath(@__DIR__, "..", "searchFunctions.jl"))
include(joinpath(@__DIR__, "..", "modelFunctions.jl"))

googleGen()
duckGen()
structTuples = Set([])
@actionGen()
switchToDuck = only(filter(a -> isnull(a.law) && a.engine isa duckDuckGo, actionList))

key = "scheduling-test"
tick = 0
agtMemory = 10
# Path graph 1 - 2 - 3: agent 3 hears of an action only through agent 2.
agtGraph = path_graph(3)
agtList = [agent(i, alias(false), 0.5, Beta(2.0, 5.0), Gamma(2.0, 1.0), 10.0, 5.0, 5.0,
                 Dict{Int64, Float64}(), engineList[1], nothing, nothing, nothing) for i in 1:3]
currentActDict = Dict{agent, Union{Nothing, Null, action}}(a => nothing for a in agtList)
scheduleActDict = Dict{agent, Union{Nothing, Null, action}}(a => nothing for a in agtList)
actionHistory = Dict(a => Dict{action, Union{Int64, Nothing}}(x => nothing for x in actionList) for a in agtList)

function resetAll!()
    for a in agtList
        a.currEngine = engineList[1]; a.prevEngine = nothing; a.lastAct = nothing
        currentActDict[a] = nothing; scheduleActDict[a] = nothing
        for x in actionList
            actionHistory[a][x] = nothing
        end
    end
end

@testset "Neighbours are scheduled on every tick and memory expires" begin
    mktempdir() do temp_dir
        global modelPaths = prepareModelPaths(resolveModelPaths(
            dataDir=joinpath(temp_dir, "results"), controlFile=joinpath(temp_dir, "ctrl.jld2")))
        a1, a2, a3 = agtList
        for t in (4, 5)  # even and odd ticks alike
            resetAll!()
            global tick = t
            currentActDict[a1] = switchToDuck
            @test takeAction(a1)
            @test scheduleActDict[a2] === switchToDuck
            @test isnothing(scheduleActDict[a3])  # not a neighbour of agent 1

            # The action travels a second hop on the following tick, whatever its parity.
            global tick = t + 1
            currentActDict[a2] = switchToDuck
            @test takeAction(a2)
            @test scheduleActDict[a3] === switchToDuck
        end

        # A neighbour that tried the action is skipped within agtMemory ticks, then eligible again.
        resetAll!()
        actionHistory[a2][switchToDuck] = 20
        currentActDict[a1] = switchToDuck
        global tick = 30
        takeAction(a1)
        @test isnothing(scheduleActDict[a2])
        global tick = 31
        takeAction(a1)
        @test scheduleActDict[a2] === switchToDuck

        # A neighbour with an action already scheduled keeps it.
        resetAll!()
        other = first(filter(!=(switchToDuck), actionList))
        scheduleActDict[a2] = other
        currentActDict[a1] = switchToDuck
        global tick = 7
        takeAction(a1)
        @test scheduleActDict[a2] === other

        # A switch to the engine already in use changes nothing and is not remembered.
        resetAll!()
        a1.currEngine = switchToDuck.engine
        global tick = 12
        beforeAct(a1, switchToDuck)
        @test isnothing(actionHistory[a1][switchToDuck])
        a1.currEngine = engineList[1]
        beforeAct(a1, switchToDuck)
        @test actionHistory[a1][switchToDuck] == 12
    end
end
