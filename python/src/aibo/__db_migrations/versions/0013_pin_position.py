"""Keep manual pin order separate from the time a chat was pinned."""

import sqlalchemy as sa
from alembic import op

revision = "0013_pin_position"
down_revision = "0012_chat_approvals"
branch_labels = None
depends_on = None


def upgrade() -> None:
    op.add_column("chats", sa.Column("pin_position", sa.Integer()))


def downgrade() -> None:
    op.drop_column("chats", "pin_position")
