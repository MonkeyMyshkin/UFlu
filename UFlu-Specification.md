# Specification: "UFlu" Shinylive app

A interactive simulation game designed for teaching basic principles of epidemic outbreak dynamics in the context of the control of an outbreak of infectious disease. The game uses two distinct apps. A client side ShinyLive app for students that runs an epidemic simulation, prompts students to make policy decisions, provides contextual information on the outbreak (include random events) and the collates summary statistics on the number of cases, deaths and estimated financial costs of the outbreak and response measures. The summary statistics are fed back into a master app to be run by the instructor that collects the results of students games and presents them back to the whole class to provide feedback on their decisions AND to illustrate the impact of stochasticity and uncertainty on epidemic outcomes. 

The client and master apps will be developed in parallel based on a common set of modules that are used to build unique outbreak scenarios. 

- Scenarios will be specified by a high level, human readable, script (e.g YAML)
- Scenarios can select from multiple epidemic simulation models implemented in C++/Rcpp for speed
- The student app is implemented in Shinylive and compiled to web assembly for speed
- The student app should be written in a modular fashion with library functions for a set of epidemic simulators, functions to parse the configuration script, a splash screen that displays a logo for the app and a menue of scenarios to choose from, a main loop that runs through the simulation handling user input, random events, providing a local summary page at the end of the "game" and then feeding back summary data to the master app
- The master app is implemented in Shinylive to be run on instructors computer

The modular design should allow the app to be extended with new scenarios and simulation models. For the first prototype we will develop a single scenario based on a single well-mixed epidemic model. After prototyping, intention will be to develop network,  spatial and possibly individual based extensions.

## 1. Requirements for scenario configuration script
- Scenarios must specify choice of epidemic simulator
- Scenarios must specify list of fixed parameters that must be consistent with inputs of simulator function
- Scenarios must specify the time-horizon for the simulation
- Scenarios must specify the set of parameters used for the model and associated costs/events
- A summary text (and graphic) to introduce the scenario 
- Scenarios will specify a list of possible interventions that map to a set of fixed parameters/effects for the given epidemic model 
- Scenarios will specify the frequency of reporting intervals and number of choices given to students
- Scenarios will specify costs associated with each intervention and the number of cases/deaths
- Scenarios will specify a list of random and deterministic events that can change model parameters (e.g. mortality rates increasing when cases exceed a threshold due to exceeding hospital capacity)
- Scenarios will specify a list of exemplar decision trees hidden to the client app but used by the master app to demonstrate the impact of stochasticity on the outcome of fixed set of choices
- Each event and intervention will link to a graphic to be used to illustrate and accompany text descriptions in the game
- Each event and intervention will be associated with text to be displayed in game

## 2. Requirements for student (client) app
- App must be as fast and responsive as possible - all simulations must run on the client side
- Simulation models run on a daily time step (discrete multinomial tau-leap) but the game operates on a coarser reporting interval - default 7 days (1 week)
- The client app opens with a splash screen with the game logo ("Qwen-Logo.png") and a list of scenarios that students can choose between (initially only the prototype scenario)
- Starting a scenario initiates the main game loop:
	- Introductory splash screen (text and image)
	- Loop over reporting intervals up to time-horizon of game
	- Display main game screen that consistents of a top panel with summary time-series graph; underneath this is a news ticker with a text description of the status of the outbreak; below this is a policy panel displaying the options for students to change policy. The policy panel should initially be implemented as a set of binary "On/Off" options for each intervention. Linked graphics should be used to illustrate the interventions, text descriptions should pop up on mouse-over to give more information.
	- As per the scenario, random or deterministic events may pop up, change model parameters and provide students with a splash screen with image and text description to say what has happened
- At the end of the game loop, a summary screen is displayed with the final epidemic curve, number of cases, number of deaths, and economic costs as specified in the scenario configuration script. This data is fed back to the master app and a option to restart the scenario or return to the selection splash screen is given.

## 3. Requirements for master app
The master app will provide summary statistics, graphs (and potentially maps) that give an overview of the classes decisions
- The master app will also provide functionality to simulate multiple replicates and calculate summary statistics for a list of examplar decision trees (specified by YAML files) to illustrate the effect of stochasticity in isolation

## 4. Prototype epidemic simulation model
- Use the epidemic models from "https://github.com/MonkeyMyshkin/epi_models" as a reference
- Prototype model should be SEIR, with gamma distributed infectious and latent periods and two stratified risk groups "Low" and "High"
- Model parameters: 2x2 matrix of transmission parameters, average exposed period, average infectious period, shape parameters for exposed and infectious periods, different disease induced mortality rate for high and low risk groups, initial number of infected in both risk groups, population size, proportion of population in high risk group. No births or background rate of mortality, relative risk of transmission to high risk group
- Transmission matrix is parameterised so that the high risk group has a higher risk of acquiring infection but the same infectiousness as low risk cases. i.e. the high risk group only differs in it's susceptibility to infection and risk of mortality.

## 5. Prototype outbreak scenario
- Single outbreak, with R0 of 1.5, negligible mortality rate in the low risk group, 100 times higher mortality rate in the high risk group. High and low risk groups have the same risk of being infected. Population size of Cambridge (UK, contemporary)
- 3 initial infected indviduals in low risk group
- List of interventions:
	- School closure, 25% reduction in transmission rate to low risk group, low cost in GBP per day of closure (illustration graphic "Qwen-School.png")
	- Lockdown, 85% reduction in transmission to all risk groups, high cost in GBP per day of closure (illustration graphic "Qwen-PositivePM.png")
- Single Event
	- If cases exceed 100 per reporting interval mortality rate in all risk groups increases by 10 times (illustration graphic "Qwen-Doctor.png")







