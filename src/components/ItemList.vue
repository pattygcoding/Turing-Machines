<script setup lang="ts">
import { computed, nextTick, ref, watch } from "vue";
import { CATEGORY_ORDER, languageTag } from "../store/data";
import type { Item } from "../types";
import { listMessage, selectLanguage, state, stateUrl, visibleItems } from "../store/session";

const groups = computed<{ name: string; items: Item[] }[]>(() => {
    if (state.sortMode === "alpha") {
        return [{ name: "", items: [...visibleItems.value].sort((a, b) => a.name.localeCompare(b.name)) }];
    }
    const byCategory: Record<string, Item[]> = {};
    for (const item of visibleItems.value) {
        const name = item.category || "Other";
        (byCategory[name] ??= []).push(item);
    }
    const names = Object.keys(byCategory);
    const ordered = CATEGORY_ORDER.filter((name) => names.includes(name))
        .concat(names.filter((name) => !CATEGORY_ORDER.includes(name)).sort((a, b) => a.localeCompare(b)));
    return ordered.map((name) => ({ name, items: byCategory[name] }));
});

// The list is real links, so every implementation can be copied, bookmarked or
// opened in a new tab; a plain left click stays in the page.
function onSelect(event: MouseEvent, id: string): void {
    if (event.button !== 0 || event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) {
        return;
    }
    event.preventDefault();
    selectLanguage(id);
}

// A deep link (/zig) has to reveal its row, not leave the list at the top with
// the highlight far below the fold.  `nearest` scrolls only the list, and only
// when the row is actually out of view.
const nav = ref<HTMLElement | null>(null);
watch(
    () => state.langId,
    async () => {
        await nextTick();
        nav.value?.querySelector<HTMLElement>('[aria-current="page"]')?.scrollIntoView({ block: "nearest" });
    },
    { immediate: true },
);
</script>

<template>
    <nav ref="nav" class="min-h-0 flex-1 overflow-y-auto px-1.5 pb-3" aria-label="Languages">
        <p v-if="visibleItems.length === 0" class="micro px-3 py-2 text-fg-dim">{{ listMessage }}</p>
        <template v-else v-for="group in groups" :key="group.name">
            <div v-if="group.name" class="flex items-baseline justify-between px-2.5 pb-1 pt-3 text-[10px] leading-4 text-fg-dim">
                <span class="font-medium text-fg-muted">{{ group.name }}</span>
                <span class="tabular-nums">{{ group.items.length }}</span>
            </div>
            <a v-for="item in group.items" :key="item.id"
               :href="stateUrl(item.id, state.tab, state.scenarioId)"
               :aria-current="item.id === state.langId ? 'page' : undefined"
               :class="['flex min-h-11 w-full items-center justify-between gap-2 rounded-md px-2.5 py-1.5 text-left text-[13px] font-medium transition focus-visible:outline focus-visible:outline-1 focus-visible:outline-accent lg:min-h-0',
                        item.id === state.langId
                            ? 'bg-accent/10 text-accent'
                            : 'text-fg-soft hover:bg-line/5 hover:text-fg']"
               @click="onSelect($event, item.id)">
                <span class="truncate">{{ item.name }}</span>
                <span class="lang-tag shrink-0" :title="item.file">{{ languageTag(item.name) }}</span>
            </a>
        </template>
    </nav>
</template>
