module BartMachine
  # How far a {BartMachineBuild} is: what R's bart_machine_progress() returns.
  #
  # - `iterations`: how many each chain has done, burn-in included; `num_iterations`: how many each will do
  # - `num_samples_completed`: the draws after the burn-in so far, of all chains; `num_samples`: those that were asked for
  # - `progress`: the share of the iterations that is done
  # - `done`: whether nothing runs any more; `stopped`: whether {BartMachineBuild#bart_machine_stop} ended the build; `failed`: whether an error did, which
  #   {BartMachineBuild#bart_machine_wait} raises
  # - `time_elapsed_in_min`, and `time_remaining_estimate`, in minutes: nil before the first iteration, after a stop and when done
  BuildProgress = Struct.new(:iterations, :num_iterations, :num_samples_completed, :num_samples, :progress, :done, :stopped, :failed, :time_elapsed_in_min,
                             :time_remaining_estimate, keyword_init: true)

  # A model that is being built in the background, made by `wait: false` of {BartMachine.bart_machine}, {BartMachine.bart_machine_extended} and
  # {BartMachine.bart_machine_ordinal} (R's `wait = FALSE`). It is no model yet: {#bart_machine_wait} returns that. `puts build` shows how far it is. The build ends with the
  # program, or when nothing refers to this object any more.
  class BartMachineBuild
    # @private
    def initialize(core, &complete)
      @core = core
      @complete = complete
      @mutex = Mutex.new
    end

    # How far the model is (R's bart_machine_progress()).
    # @param verbose [Boolean] also print it, as R does
    # @return [BuildProgress]
    def bart_machine_progress(verbose: false)
      now = @core.progress
      $stdout.print(Core.build_text(now, false)) if verbose
      of = now.to_h { |name, _, values| [name.to_sym, values.unpack("d*")] }
      whole = ->(name) { of[name][0].to_i }
      flag = ->(name) { of[name][0] != 0 }
      remaining = of[:time_remaining_estimate][0]
      BuildProgress.new(iterations: of[:iterations].map(&:to_i), num_iterations: whole[:num_iterations], num_samples_completed: whole[:num_samples_completed],
                        num_samples: whole[:num_samples], progress: of[:progress][0], done: flag[:done], stopped: flag[:stopped], failed: flag[:failed],
                        time_elapsed_in_min: of[:time_elapsed_in_min][0], time_remaining_estimate: remaining.nan? ? nil : remaining).freeze
    end

    # Ends the build early, and returns at once (R's bart_machine_stop()). {#bart_machine_wait} then gives the model with the draws that were made after the burn-in, the same number
    # from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its
    # seed, num_chains and num_samples gives. A build that has ended stays as it is.
    # @param verbose [Boolean] print what R prints
    # @return [BartMachineBuild] this build
    def bart_machine_stop(verbose: false)
      was_running = @core.stop
      $stdout.print(Core.build_stop_text(was_running)) if verbose
      self
    end

    # Waits until the model is built and returns it (R's bart_machine_wait()), the same one every time. With a `seed` it is the model that `wait: true` gives. Other threads of
    # Ruby run meanwhile; Ctrl+C, Timeout and Thread#raise end the waiting, not the build. A RuntimeError if the build failed, or was stopped before the burn-in was
    # over, as there are no draws then.
    # @return [Model, ExtendedModel]
    def bart_machine_wait
      @core.wait
      @mutex.synchronize do
        if @complete
          @model = @complete.call(@core.extended? ? @core.extended_model : @core.plain_model)
          @complete = nil
        end
        @model
      end
    end

    # What R prints of the build
    def to_s = Core.build_text(@core.progress, true).chomp
    alias inspect to_s

    # @private
    def marshal_dump = raise(TypeError, "a build cannot be saved: the model that bart_machine_wait returns can")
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
