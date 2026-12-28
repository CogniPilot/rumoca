//! Reenter checked fold edges in their original queue order.

use super::{Projection, dae, fold_nodes};

impl<'dae> Projection<'_, 'dae> {
    pub(super) fn replay_fold_node(
        &mut self,
        function: dae::FunctionId<'dae>,
        node: &fold_nodes::Node<'dae>,
    ) -> bool {
        let Some(recipe) = self.cache.fold_recipes.get(node).cloned() else {
            #[cfg(test)]
            {
                self.cache.fold_walks += 1;
            }
            return false;
        };
        #[cfg(test)]
        {
            self.cache.fold_reuses += 1;
        }
        let capture = self
            .function_summary_captures
            .last_mut()
            .filter(|capture| capture.function == function.index())
            .expect("the active summary owns this fold");
        capture
            .dependencies
            .insert_completed(recipe.direct(), &self.cache.replay_plans);
        capture.folds.replay_edges(&recipe);
        capture.folds.finish_node();
        true
    }
}
