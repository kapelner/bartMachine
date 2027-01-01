module BartMachine
  # How far a {BartMachineBuild} is: what R's bart_machine_progress() returns.
  #
  # - `iterations`: how many each chain has done, burn-in included; `num_iterations`: how many each will do. With several models an Array per chain with a number for each
  #   model, and an Array with a number for each model
  # - `num_samples_completed`: the draws after the burn-in so far, of all chains; with several models those that all have, and for causal effects those of the outcome model;
  #   `num_samples`: those that were asked for
  # - `progress`: the share of the iterations that is done; with several models or a cross-validation, about the share of all the work
  # - `done`: whether nothing runs any more; `stopped`: whether {BartMachineBuild#bart_machine_stop} ended the build; `failed`: whether an error did, which
  #   {BartMachineBuild#bart_machine_wait} raises
  # - `time_elapsed_in_min`, and `time_remaining_estimate`, in minutes: nil before the first iteration, after a stop and when done
  # - `models`: the names of the models, if there are several ("propensity" and "outcome", "event_1" and "event_2", "zero" and "positive", ...); else nil
  # - `cross_validated`: of a cross-validation, about the share of it that is done; `iterations` and `num_samples_completed` are those of the model after it. Else nil
  # - `convergence`: a {BuildConvergence}; nil if it was not asked for, and for the kinds of model that do not show their draws
  # - `sampling_error`: of the mean prediction, as a share of the variance of y. It falls as chains or draws are added and is no sign of convergence. nil if it is not known
  # - `draws` and `figure`: only of {BartMachineBuild#bart_machine_watch}, else nil: the draws of every iteration of every chain so far, burn-in included, as the columns "chain" (from 1),
  #   "iteration" (from 0, the start), "sigsq" (if the model has a single sigma^2) and "num_leaves" (of all trees); and their plot, a {Figure}, nil before the first iteration
  BuildProgress = Struct.new(:iterations, :num_iterations, :num_samples_completed, :num_samples, :progress, :done, :stopped, :failed, :time_elapsed_in_min,
                             :time_remaining_estimate, :models, :cross_validated, :convergence, :sampling_error, :draws, :figure, keyword_init: true)

  # The convergence of the draws after the burn-in so far, the same number from every chain: the list `convergence` of R's bart_machine_progress().
  #
  # - `diagnostics`: the columns "quantity", "rhat", "ess_bulk" and "ess_tail", with a value for "f(x)", the largest R-hat and the smallest effective sizes of `num_rows`
  #   training rows, and, if the model has a single one, for "sigma^2" (NaN where there is no number)
  # - `num_rows`, `num_chains`, `num_draws_per_chain`; `every`: if more than 1, only 1 of every so many of these draws was used
  # - `reason`: why there are no numbers; nil if there are
  BuildConvergence = Struct.new(:diagnostics, :num_rows, :num_chains, :num_draws_per_chain, :every, :reason, keyword_init: true)

  # A model that is being built in the background, made by `wait: false` of {BartMachine.bart_machine} and the other functions that build a
  # model (R's `wait = FALSE`). It is no model yet: {#bart_machine_wait} returns that. `puts build` shows how far it is. The build ends with the
  # program, or when nothing refers to this object any more.
  class BartMachineBuild
    # @private
    def initialize(core, &complete)
      @core = core
      @complete = complete
      @mutex = Mutex.new
    end

    # How far the model is, and how well its chains agree so far (R's bart_machine_progress()).
    # @param verbose [Boolean] also print it, as R does
    # @param convergence [Boolean] whether to calculate the convergence and the sampling error, which can take a second or two when there are many draws (other threads of Ruby run
    #   meanwhile). Only the models of {BartMachine.bart_machine} for up to two classes, {BartMachine.bart_machine_extended} and {BartMachine.bart_machine_ordinal} have them. They only
    #   inform: a small R-hat does not prove convergence, and stopping when it looks good makes it too optimistic
    # @return [BuildProgress]
    def bart_machine_progress(verbose: false, convergence: true)
      now = @core.progress(convergence ? true : false, false)
      $stdout.print(Core.build_text(now, false)) if verbose
      progress_of(now)
    end

    # Plots the draws so far until the build has ended (R's bart_machine_watch()): sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with
    # a gray line at the end of the burn-in and the convergence so far as subtitle. The block gets every plot, and may show it or write it to a file again and again:
    #
    #     build.bart_machine_watch(time_delay_in_seconds: 1) { |now| now.figure.save("build.png") }
    #
    # Other threads of Ruby run meanwhile. Ctrl+C, Timeout and Thread#raise end the watching, not the build, and watching does not change the model. An ArgumentError for the kinds of model
    # that do not show their draws while they are built, those whose progress has no `convergence`.
    # @param time_delay_in_seconds [Numeric, nil] the time between two plots, at least 0.1; nil plots once
    # @param verbose [Boolean] also print the progress every time, as R does
    # @yieldparam now [BuildProgress] with its `figure` and `draws`; the block is not called before the first iteration
    # @yieldreturn [Object] false ends the watching, not the build
    # @return [BuildProgress] the last of them
    def bart_machine_watch(time_delay_in_seconds: 5, verbose: false)
      unless time_delay_in_seconds.nil? || (time_delay_in_seconds.is_a?(Numeric) && time_delay_in_seconds >= 0.1 && time_delay_in_seconds.to_f.finite?)
        raise ArgumentError, "time_delay_in_seconds must be a number of at least 0.1, or nil to plot once"
      end

      loop do
        seen = @core.progress(true, true)
        $stdout.print(Core.build_text(seen, false)) if verbose
        now = progress_of(seen, draws: true)
        go_on = now.figure.nil? || !block_given? || yield(now)
        return now if now.done || time_delay_in_seconds.nil? || go_on == false

        @core.wait(time_delay_in_seconds.to_f)
      end
    end

    # Ends the build early, and returns at once (R's bart_machine_stop()). {#bart_machine_wait} then gives the model with the draws that were made after the burn-in, the same number
    # from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its
    # seed, num_chains and num_samples gives. A build that has ended stays as it is.
    #
    # The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model
    # of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
    # @param verbose [Boolean] print what R prints
    # @return [BartMachineBuild] this build
    def bart_machine_stop(verbose: false)
      was_running = @core.stop
      $stdout.print(Core.build_stop_text(was_running)) if verbose
      self
    end

    # Waits until the model is built and returns it (R's bart_machine_wait()), the same one every time: what the function that started it returns with `wait: true`,
    # a {FitCV} of a cross-validation. With a `seed` it is the model that `wait: true` gives. Other threads of Ruby run meanwhile; Ctrl+C, Timeout and Thread#raise end the waiting, not
    # the build. A RuntimeError if the build failed, or was stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a
    # cross-validation.
    # @return [Model, ExtendedModel, MulticlassModel, WrapperModel, BcfModel, FitCV]
    def bart_machine_wait
      @core.wait(-1.0)
      @mutex.synchronize do
        if @complete
          @model = @complete.call(built)
          @complete = nil
        end
        @model
      end
    end

    # What R prints of the build
    def to_s = Core.build_text(@core.progress(true, false), true).chomp
    alias inspect to_s

    # @private
    def marshal_dump = raise(TypeError, "a build cannot be saved: the model that bart_machine_wait returns can")

    private

    # The functions that give the model, by the engine's number of its kind
    MODELS = { 1 => :extended_model, 2 => :multiclass_model, 3 => :wrapper_model, 4 => :bcf_model }.freeze
    private_constant :MODELS

    # The model of the engine; -1: a cross-validation that was stopped before it chose the kind, whose error plain_model raises
    def built = @core.public_send(MODELS.fetch(@core.kind, :plain_model))

    # What the engine says of a build, as the Struct
    def progress_of(now, draws: false)
      of = now.to_h { |name, _, values| [name.to_sym, values.is_a?(Array) ? values : values.unpack("d*")] }
      figure = Figure.new([Core.figure_build_draws(now)]) if draws && of[:draws_chain] != [] # an ArgumentError for a kind of model that shows none
      whole = ->(name) { of[name][0].to_i }
      flag = ->(name) { of[name][0] != 0 }
      known = ->(name) { of[name] && !of[name][0].nan? ? of[name][0] : nil }
      iterations, num_iterations = of.values_at(:iterations, :num_iterations).map { |values| values.map(&:to_i) }
      models = of[:models]
      iterations = iterations.each_slice(iterations.size / models.size).to_a.transpose if models # a column per model
      BuildProgress.new(iterations: iterations, num_iterations: models ? num_iterations : num_iterations[0], num_samples_completed: whole[:num_samples_completed],
                        num_samples: whole[:num_samples], progress: of[:progress][0], done: flag[:done], stopped: flag[:stopped], failed: flag[:failed],
                        time_elapsed_in_min: of[:time_elapsed_in_min][0], time_remaining_estimate: known[:time_remaining_estimate], models: models,
                        cross_validated: known[:cross_validated], convergence: convergence_of(of), sampling_error: known[:sampling_error],
                        **(draws ? { draws: draws_of(of), figure: figure } : {})).freeze
    end

    def draws_of(progress)
      columns = %w[chain iteration sigsq num_leaves].select { |name| progress.key?(:"draws_#{name}") }
      columns.to_h { |name| [name, name == "sigsq" ? progress[:draws_sigsq] : progress[:"draws_#{name}"].map(&:to_i)] }
    end

    def convergence_of(progress)
      return unless progress.key?(:convergence_quantity)

      part = ->(name) { progress[:"convergence_#{name}"] }
      numbers = %i[num_rows num_chains num_draws_per_chain every].to_h { |name| [name, part[name][0].to_i] }
      reason = part[:reason][0]
      BuildConvergence.new(diagnostics: %w[quantity rhat ess_bulk ess_tail].to_h { |name| [name, part[name]] }, **numbers, reason: reason.empty? ? nil : reason).freeze
    end
  end

  class << self
    private

    # What wait: false cannot be used with
    def refuse_in_background(wait, progress)
      raise ArgumentError, "wait must be true or false" unless [true, false].include?(wait)
      raise ArgumentError, "progress is not called with wait: false: ask bart_machine_progress of the build instead" unless wait || progress.nil?
    end
  end
end
